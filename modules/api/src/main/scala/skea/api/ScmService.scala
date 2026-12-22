package skea.api

import sbirds.db.*
import sbirds.observe.Log

import sbirds.shared.AppError

import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import skea.core.*
import skea.db.*
import skea.integrations.*
import skea.shared.*

import java.nio.charset.StandardCharsets
import java.util.UUID
import scala.concurrent.duration.*

/**
 * ソースコード管理との連携（Webhook の受信・ポーリング）。タスクID（と「コミットのリンクにも使う」カスタムフィールドの値のキー）で、コミット（メッセージ）・プルリクエスト（タイトル・説明・ブランチ名）・
 * ブランチ（名前）をタスクにリンクする。
 */
final class ScmService(integ: IntegrationStore,
                       tasks: TaskStore,
                       projects: ProjectStore,
                       hub: EventHub,
                       api: ScmApi,
                       lock: JobLock) {

  /** 受信した Webhook。リンクしたもの（コミット・プルリクエスト・ブランチ）の数を返す。受け付けたら、届いた日時を残す。 */
  def receive(repoId: UUID, headers: Headers, body: Array[Byte]): Res[Int] =
    receiveWith(repoId, headers, body).flatTap {
      case Right(_) => integ.touchHook(repoId).handleError(_ => ())
      case Left(_) => IO.unit
    }

  private def receiveWith(repoId: UUID, headers: Headers, body: Array[Byte]): Res[Int] =
    integ.repo(repoId).flatMap {
      case None => IO.pure(Left(AppError(ErrorCode.ScmRepoNotFound)))
      case Some(r) =>
        ScmProvider.parse(r.provider) match {
          case None => IO.pure(Left(AppError(ErrorCode.ScmProviderUnknown)))
          // 署名の秘密を開けなければ受け付けない（空の秘密で確かめない）
          case Some(p) if !r.secret.exists(ScmWebhook.verify(p, _, headers, body)) =>
            IO.pure(Left(AppError(ErrorCode.ScmSignatureInvalid)))
          case Some(p) if ScmWebhook.isPull(p, headers) =>
            ScmWebhook.pull(p, text(body)) match {
              case Left(e) => IO.pure(Left(AppError(ErrorCode.InvalidInput, e)))
              case Right(pr) => Integrations.called("scm.webhook", "ok") *> linkPull(r, pr).map(Right(_))
            }
          case Some(p) if ScmWebhook.event(p, headers).contains("workflow_run") =>
            ScmWebhook.run(p, text(body)) match {
              case Left(e) => IO.pure(Left(AppError(ErrorCode.InvalidInput, e)))
              case Right(None) => IO.pure(Right(0))
              case Right(Some(run)) =>
                tasks.setPullCi(
                  r.id,
                  run.repo.getOrElse(r.name),
                  run.headSha,
                  run.workflow,
                  run.conclusion,
                  safeUrl(run.url)
                ).map(Right(_))
            }
          case Some(p) if ScmWebhook.isRefEvent(p, headers) =>
            ScmWebhook.branches(p, ScmWebhook.event(p, headers), text(body)) match {
              case Left(e) => IO.pure(Left(AppError(ErrorCode.InvalidInput, e)))
              case Right(bs) => Integrations.called("scm.webhook", "ok") *> linkBranches(r, bs).map(Right(_))
            }
          case Some(p) if !ScmWebhook.isPush(p, headers) => IO.pure(Right(0))
          case Some(p) =>
            (
              ScmWebhook.commits(p, text(body)),
              ScmWebhook.branches(p, ScmWebhook.event(p, headers), text(body))
            ).tupled match {
              case Left(e) => IO.pure(Left(AppError(ErrorCode.InvalidInput, e)))
              case Right((cs, bs)) =>
                Integrations.called("scm.webhook", "ok") *>
                  (linkAll(r, cs), linkBranches(r, bs)).mapN(_ + _).map(Right(_))
            }
        }
    }

  /** 一括監視で組織名などを指定したときは、その配下のリポジトリだけ（ほかは false）。 */
  private def inScope(r: RepoRow, repo: Option[String]): Boolean =
    Option.when(r.allRepos)(r.name.trim.toLowerCase).filter(_.nonEmpty).forall(o =>
      repo.exists(_.toLowerCase.startsWith(o + "/"))
    )

  /**
   * 文章に含まれるキーのタスク。プロジェクトのキーのもの（SKEA-12）と、「コミットのリンクにも使う」カスタムフィールドの値に
   * 含まれるもの（移行元の Jira の課題キーなど）。重複は除く。返すのは (タスク, 今のプロジェクト)
   * （別のプロジェクトへ移したタスクも、前のキーで見つかる. 出来事は今のプロジェクトに出す）。
   */
  private def taskIds(p: Project, text: String): IO[List[(UUID, UUID)]] = {
    val keys = TaskKeys.extract(text)
    (tasks.idsByKeys(p.id, keys.filter(_.startsWith(p.key + "-"))), tasks.idsByFieldKeys(p.id, keys))
      .mapN((own, byField) => (own.values.toList ++ byField.map(_._2)).distinct)
      .flatMap(ids => tasks.projectsOf(ids).map(ps => ids.flatMap(id => ps.get(id).map(id -> _))))
  }

  /**
   * ブランチを、名前のタスクIDでタスクにリンクする（push のたびに呼ぶ. あれば URL を新しくし、消されたら消した印を付ける）。
   * 新しくリンクした数を返す。
   */
  def linkBranches(r: RepoRow, bs: List[ScmBranch]): IO[Int] =
    projects.find(r.projectId).flatMap {
      case None => IO.pure(0)
      case Some(p) =>
        bs.filter(b => inScope(r, b.repo)).traverse { b =>
          val repo = b.repo.getOrElse(r.name)
          if b.deleted then tasks.markBranchDeleted(r.id, repo, b.name).as(0)
          else {
            taskIds(p, b.name.toUpperCase).flatMap(_.traverse((tid, _) =>
              tasks.linkBranch(tid, r.id, repo, b.name, safeUrl(b.url)).map(n => if n then 1 else 0)
            )).map(_.sum)
          }
        }.map(_.sum)
    }

  /** コミットをメッセージのタスクIDでタスクにリンクする。emit が false なら出来事を出さない（過去の分の取り込み）。 */
  def linkAll(r: RepoRow, commits: List[ScmCommit], emit: Boolean = true): IO[Int] =
    projects.find(r.projectId).flatMap {
      case None => IO.pure(0)
      case Some(p) =>
        commits.filter(c => inScope(r, c.repo)).traverse { c =>
          val repo = c.repo.getOrElse(r.name)
          taskIds(p, c.message).flatMap(_.traverse { (tid, pid) =>
            tasks.linkCommit(tid, r.id, repo, c.sha, c.message, safeUrl(c.url), c.author, c.branch, c.at).flatMap {
              isNew =>
                if !isNew then IO.pure(0)
                else if !emit then IO.pure(1)
                else
                  hub.emitSystem(
                    pid,
                    Some(tid),
                    "scm",
                    EventKind.CommitLinked,
                    Json.obj(
                      "sha" -> c.sha.asJson,
                      "message" -> c.message.take(500).asJson,
                      "url" -> safeUrl(c.url).asJson,
                      "author" -> c.author.asJson,
                      "repo" -> repo.asJson,
                      "branch" -> c.branch.asJson
                    )
                  ).as(1)
            }
          }).map(_.sum)
        }.map(_.sum)
    }

  private def text(body: Array[Byte]): String = new String(body, StandardCharsets.UTF_8)

  /** 画面のリンクにしてよい URL（http・https）だけ。ほかは空。 */
  private def safeUrl(u: String): String = skea.shared.Urls.http(u).getOrElse("")

  /**
   * プルリクエストを、タイトル・説明・ブランチ名のタスクキーでタスクにリンクする。
   * 新しくリンクしたら pull.linked、マージされたら pull.merged を出す（自動化のトリガー。マージでタスクを完了にするなど）。
   * emit が false なら出さない（過去の分の取り込み. 古いマージで自動化が動かないように. 数は新しく紐付けたものだけ）。
   */
  def linkPull(r: RepoRow, pr: ScmPull, emit: Boolean = true): IO[Int] =
    projects.find(r.projectId).flatMap {
      case None => IO.pure(0)
      case Some(p) =>
        val repo = pr.repo.getOrElse(r.name)
        if !inScope(r, Some(repo)) then IO.pure(0)
        else {
          taskIds(p, pr.title + "\n" + pr.body + "\n" + pr.branch.getOrElse("").toUpperCase).flatMap(_.traverse {
            (tid, pid) =>
              tasks.linkPull(
                tid,
                r.id,
                repo,
                pr.number,
                pr.title.take(300),
                safeUrl(pr.url),
                pr.state,
                pr.branch,
                pr.headSha
              )
                .flatMap { prev =>
                  val detail = Json.obj(
                    "number" -> pr.number.asJson,
                    "title" -> pr.title.take(300).asJson,
                    "url" -> safeUrl(pr.url).asJson,
                    "repo" -> repo.asJson,
                    "branch" -> pr.branch.asJson,
                    "state" -> pr.state.asJson
                  )
                  val linked = hub.emitSystem(pid, Some(tid), "scm", EventKind.PullLinked, detail).whenA(prev.isEmpty)
                  val merged = hub.emitSystem(pid, Some(tid), "scm", EventKind.PullMerged, detail)
                    .whenA(pr.state == "merged" && !prev.contains("merged"))
                  // 過去の分の取り込み（emit なし）では、新しく紐付けたものだけを数える（すでにあれば状態を書き直すだけ）
                  (linked *> merged).whenA(emit).as(if !emit && prev.isDefined then 0 else 1)
                }
          }).map(_.sum)
        }
    }

  /**
   * Webhook を相手のサービスに登録する（ScmHooks）. 秘密の値が無ければ作ってから登録する. 結果（失敗のわけ）はリポジトリに残す.
   * 全部失敗したら Left、一括監視の spiwakawaka で一部だけ失敗したら、結果の failed に入れる.
   */
  def registerHook(r: RepoRow, hookUrl: String): Res[skea.integrations.ScmHookResult] =
    (ScmProvider.parse(r.provider), r.token) match {
      case (None, _) => IO.pure(Left(AppError(ErrorCode.ScmProviderUnknown)))
      case (_, None) => IO.pure(Left(AppError(ErrorCode.ScmTokenMissing)))
      case (Some(p), Some(token)) =>
        (
          NetGuard.check(r.webUrl),
          r.apiUrl.filter(_.trim.nonEmpty).fold(IO.pure(Right(()): Either[String, Unit]))(NetGuard.check)
        ).tupled.flatMap {
          case (Left(m), _) => IO.pure(Left(AppError(ErrorCode.InvalidInput, m)))
          case (_, Left(m)) => IO.pure(Left(AppError(ErrorCode.InvalidInput, m)))
          case _ =>
            val secret = r.secret.fold {
              val s = sbirds.auth.Crypto.randomToken(24)
              integ.resetRepoSecret(r.id, s).as(s)
            }(IO.pure)
            secret.flatMap(sec => api.hooks.register(p, r.webUrl, r.apiUrl, r.name, r.allRepos, hookUrl, sec, token))
              .flatMap {
                case Left(e) =>
                  integ.markHook(r.id, Some(e)) *> Integrations.called("scm.hook", "error") *>
                    IO.pure(Left(AppError(ErrorCode.ScmHookRegisterFailed, e)))
                case Right(res) =>
                  integ.markHook(r.id, Option.when(res.failed.nonEmpty)(res.failed.mkString("\n"))) *>
                    Integrations.called("scm.hook", "ok").as(Right(res))
              }
        }
    }

  def poll(r: RepoRow): Res[Int] =
    (ScmProvider.parse(r.provider), r.token) match {
      case (Some(p), Some(token)) =>
        (
          NetGuard.check(r.webUrl),
          r.apiUrl.filter(_.trim.nonEmpty).fold(IO.pure(Right(()): Either[String, Unit]))(NetGuard.check)
        ).tupled.flatMap {
          case (Left(m), _) => IO.pure(Left(AppError(ErrorCode.InvalidInput, m)))
          case (_, Left(m)) => IO.pure(Left(AppError(ErrorCode.InvalidInput, m)))
          case _ => pollWith(r, p, token)
        }
      case (None, _) => IO.pure(Left(AppError(ErrorCode.ScmProviderUnknown)))
      case (_, None) => IO.pure(Left(AppError(ErrorCode.ScmTokenMissing)))
    }

  private def pollWith(r: RepoRow, p: ScmProvider, token: String): Res[Int] =
    sbirds.observe.Telemetry.span("scm.poll", "scm.provider" -> r.provider) {
      val commits =
        if !r.allRepos then api.recentCommits(p, r.webUrl, r.apiUrl, r.name, r.branch, token)
        else
          // 一括監視: 最近更新されたリポジトリごとに取得する（取得できないリポジトリは飛ばす）
          api.recentRepos(p, r.webUrl, r.apiUrl, Option(r.name.trim).filter(_.nonEmpty), token).flatMap(_.flatTraverse(
            n =>
              api.recentCommits(p, r.webUrl, r.apiUrl, n, None, token).map(_.map(_.copy(repo = Some(n)))).handleError(
                _ =>
                  Nil
              )
          ))
      commits.attempt.flatMap {
        case Left(e) =>
          Integrations.called("scm.poll", "error") *>
            Log.report(ErrorCode.ScmPollFailed, s"${r.id}: ${e.getMessage}", e) *>
            IO.pure(Left(AppError(ErrorCode.ScmCommitsUnavailable)))
        case Right(cs) => Integrations.called("scm.poll", "ok") *>
            linkAll(r, cs).flatTap(_ => integ.markPolled(r.id, cs.headOption.map(_.sha))).map(Right(_))
      }
    }

  // ---------------------------------------------------------------- 過去の分の取り込み

  /**
   * 過去の分（コミット・プルリクエスト・ブランチ）を API で遡って読み、タスクキーで紐付ける（裏で動かし、進み具合と結果は scm_repo.backfill）。
   * 一括監視なら、配下のすべてのリポジトリ（上限 500）. 紐付けても出来事は出さない（古いマージで自動化が一斉に動かないように）。
   * 動いているものがあれば始めない。
   */
  def startBackfill(r: RepoRow, since: Option[java.time.LocalDate]): Res[RepoBackfillDto] =
    (ScmProvider.parse(r.provider), r.token) match {
      case (None, _) => IO.pure(Left(AppError(ErrorCode.ScmProviderUnknown)))
      case (_, None) => IO.pure(Left(AppError(ErrorCode.ScmTokenMissing)))
      case (Some(p), Some(token)) =>
        (
          NetGuard.check(r.webUrl),
          r.apiUrl.filter(_.trim.nonEmpty).fold(IO.pure(Right(()): Either[String, Unit]))(NetGuard.check)
        ).tupled.flatMap {
          case (Left(m), _) => IO.pure(Left(AppError(ErrorCode.InvalidInput, m)))
          case (_, Left(m)) => IO.pure(Left(AppError(ErrorCode.InvalidInput, m)))
          case _ =>
            IO.realTimeInstant.flatMap { now =>
              val st = RepoBackfillDto("running", now, since = since.map(_.toString))
              integ.startBackfill(r.id, st.asJson).flatMap {
                case false => IO.pure(Left(AppError(ErrorCode.ScmBackfillRunning)))
                case true =>
                  val from = since.map(_.atStartOfDay(java.time.ZoneOffset.UTC).toInstant)
                  backfillWith(r, p, token, from, st)
                    .flatMap(done =>
                      IO.realTimeInstant.flatMap(t =>
                        integ.setBackfill(r.id, done.copy(state = "done", finishedAt = Some(t)).asJson)
                      )
                    )
                    .handleErrorWith(e =>
                      Log.report(ErrorCode.ScmPollFailed, s"backfill ${r.id}: ${e.getMessage}", e) *>
                        IO.realTimeInstant.flatMap(t =>
                          integ.setBackfill(
                            r.id,
                            st.copy(
                              state = "failed",
                              finishedAt = Some(t),
                              errors = List(Option(e.getMessage).getOrElse("取得できませんでした").take(300))
                            ).asJson
                          )
                        )
                    )
                    .start.as(Right(st))
              }
            }
        }
    }

  /** リポジトリごとに読んで紐付ける（読めなかったリポジトリは飛ばして errors に書く. 10 リポジトリごとに進み具合を書く）。 */
  private def backfillWith(r: RepoRow,
                           p: ScmProvider,
                           token: String,
                           since: Option[java.time.Instant],
                           st0: RepoBackfillDto): IO[RepoBackfillDto] =
    sbirds.observe.Telemetry.span("scm.backfill", "scm.provider" -> r.provider) {
      val names =
        if r.allRepos then api.allRepos(p, r.webUrl, r.apiUrl, Option(r.name.trim).filter(_.nonEmpty), token)
        else IO.pure(List(r.name))
      names.flatMap(_.zipWithIndex.foldLeftM(st0) { case (st, (n, i)) =>
        val one = for {
          cs <- api.commitsSince(p, r.webUrl, r.apiUrl, n, Option.unless(r.allRepos)(r.branch).flatten, token, since)
          c <- linkAll(r, cs.map(_.copy(repo = Some(n))), emit = false)
          ps <- api.pullsSince(p, r.webUrl, r.apiUrl, n, token, since)
          pl <- ps.traverse(linkPull(r, _, emit = false)).map(_.sum)
          bs <- api.branches(p, r.webUrl, r.apiUrl, n, token)
          b <- linkBranches(r, bs)
        } yield st.copy(
          repos = st.repos + 1,
          commits = st.commits + c,
          pulls = st.pulls + pl,
          branches = st.branches + b
        )
        one.handleError(e =>
          st.copy(errors = (st.errors :+ s"$n: ${Option(e.getMessage).getOrElse("読めませんでした").take(200)}").take(10))
        ).flatTap(x => integ.setBackfill(r.id, x.asJson).whenA((i + 1) % 10 == 0))
      })
    } <* Integrations.called("scm.backfill", "ok")

  /** トークンを登録したリポジトリを5分ごとに確認する（複数ノードでも1つだけが動く）。 */
  def pollLoop: IO[Nothing] =
    Periodic.run(1.minute, 5.minutes, ErrorCode.ScmPollingFailed)(
      lock.exclusive("scm-poll", 4.minutes)(integ.pollableRepos.flatMap(_.traverse_(r => poll(r).void)))
    )
}
