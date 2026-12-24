package skea.api

import sbirds.db.*
import sbirds.observe.Log

import sbirds.shared.AppError

import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.client.UnexpectedStatus
import skea.core.*
import skea.db.*
import skea.integrations.*
import skea.shared.*

import java.nio.charset.StandardCharsets
import java.time.Instant
import java.util.UUID
import scala.concurrent.duration.*

/**
 * ソースコード管理との連携（Webhook の受信・ポーリング）。タスクID（と「コミットのリンクにも使う」カスタムフィールドの値のキー）で、コミット（メッセージ）・プルリクエスト（タイトル・説明・ブランチ名）・
 * ブランチ（名前）をタスクにリンクする。
 */
final class ScmService(integ: IntegrationStore,
                       tasks: TaskStore,
                       scm: ScmStore,
                       targets: ScmTargets,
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
    !r.allRepos || r.name.trim.isEmpty || repo.exists(ScmTargets.covers(r, _))

  /**
   * 結び付ける先を決めて、1 件ずつ f で結び付け、数を合わせる. item は（リポジトリ名, キーを探す文章）.
   */
  private def linkEach[A](r: RepoRow, as: List[A])(item: A => (Option[String], String))(
    f: (A, String, ScmTarget) => IO[Int]): IO[Int] = {
    val xs = as.map(a => (a, item(a))).collect {
      case (a, (repo, text)) if inScope(r, repo) =>
        (a, repo.getOrElse(r.name), text)
    }
    targets.resolve(r, xs.map((_, repo, text) => repo -> text)).flatMap(ts =>
      xs.zip(ts).traverse { case ((a, repo, _), to) => to.traverse(f(a, repo, _)).map(_.sum) }.map(_.sum)
    )
  }

  /**
   * ブランチを、名前のタスクIDでタスクにリンクする（push のたびに呼ぶ. あれば URL を新しくし、消されたら消した印を付ける）。
   * 新しくリンクした数を返す。
   */
  def linkBranches(r: RepoRow, bs: List[ScmBranch]): IO[Int] = {
    val (gone, live) = bs.filter(b => inScope(r, b.repo)).partition(_.deleted)
    gone.traverse_(b => tasks.markBranchDeleted(r.id, b.repo.getOrElse(r.name), b.name)) *>
      linkEach(r, live)(b => (b.repo, b.name.toUpperCase))((b, repo, to) =>
        tasks.linkBranch(to.taskId, r.id, repo, b.name, safeUrl(b.url)).map(n => if n then 1 else 0)
      )
  }

  /** コミットをメッセージのタスクIDでタスクにリンクする。emit が false のものは出来事を出さない（過去の分の取り込み）。 */
  def linkAll(r: RepoRow, commits: List[ScmCommit], emit: ScmCommit => Boolean = _ => true): IO[Int] =
    linkEach(r, commits)(c => (c.repo, c.message))((c, repo, to) =>
      tasks.linkCommit(to.taskId, r.id, repo, c.sha, c.message, safeUrl(c.url), c.author, c.branch, c.at).flatMap {
        case false => IO.pure(0)
        case true if !emit(c) => IO.pure(1)
        case true =>
          hub.emitSystem(
            to.projectId,
            Some(to.taskId),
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
    )

  private def text(body: Array[Byte]): String = new String(body, StandardCharsets.UTF_8)

  /** 画面のリンクにしてよい URL（http・https）だけ。ほかは空。 */
  private def safeUrl(u: String): String = skea.shared.Urls.http(u).getOrElse("")

  /** Webhook のプルリクエストを結び付ける（数は、すでにあって状態を書き直しただけのものも含む）。 */
  private def linkPull(r: RepoRow, pr: ScmPull): IO[Int] = linkPulls(r, List(pr), _ => true, onlyNew = false)

  /**
   * プルリクエストを、タイトル・説明・ブランチ名のタスクキーでタスクにリンクする。
   * 新しくリンクしたら pull.linked、マージされたら pull.merged を出す（自動化のトリガー。マージでタスクを完了にするなど）。
   * emit が false のものは出さない（過去の分の取り込み. 古いマージで自動化が動かないように）。
   * onlyNew なら、数えるのは新しく紐付けたものだけ（過去の分・同じものを何度も読む定期の取り込み）。
   */
  private def linkPulls(r: RepoRow, prs: List[ScmPull], emit: ScmPull => Boolean, onlyNew: Boolean = true): IO[Int] =
    linkEach(r, prs)(pr =>
      (Some(pr.repo.getOrElse(r.name)), s"${pr.title}\n${pr.body}\n${pr.branch.getOrElse("").toUpperCase}")
    ) {
      (pr, repo, to) =>
        tasks.linkPull(
          to.taskId,
          r.id,
          repo,
          pr.number,
          pr.title.take(300),
          safeUrl(pr.url),
          pr.state,
          pr.branch,
          pr.headSha
        ).flatMap { prev =>
          val detail = Json.obj(
            "number" -> pr.number.asJson,
            "title" -> pr.title.take(300).asJson,
            "url" -> safeUrl(pr.url).asJson,
            "repo" -> repo.asJson,
            "branch" -> pr.branch.asJson,
            "state" -> pr.state.asJson
          )
          def event(kind: String) = hub.emitSystem(to.projectId, Some(to.taskId), "scm", kind, detail)
          val linked = event(EventKind.PullLinked).whenA(prev.isEmpty)
          val merged = event(EventKind.PullMerged).whenA(pr.state == "merged" && !prev.contains("merged"))
          (linked *> merged).whenA(emit(pr)).as(if onlyNew && prev.isDefined then 0 else 1)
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
          case (Left(m), _) => rejected(r, AppError(ErrorCode.InvalidInput, m))
          case (_, Left(m)) => rejected(r, AppError(ErrorCode.InvalidInput, m))
          case _ => pollWith(r, p, token)
        }
      case (None, _) => rejected(r, AppError(ErrorCode.ScmProviderUnknown))
      // 保存してあるのに開けない（APP_SECRET を変えたなど）. 待っても直らない
      case (_, None) if r.hasToken =>
        integ.markPollError(r.id, "保存してあるトークンを読めません（入れ直してください）", auth = true)
          .as(Left(AppError(ErrorCode.ScmTokenMissing)))
      case (_, None) => IO.pure(Left(AppError(ErrorCode.ScmTokenMissing)))
    }

  /** 相手に送る前に断ったもの（内部のアドレスなど）も、最後の失敗に残す. */
  private def rejected(r: RepoRow, e: AppError): Res[Int] = integ.markPollError(r.id, e.message).as(Left(e))

  private def pollWith(r: RepoRow, p: ScmProvider, token: String): Res[Int] =
    sbirds.observe.Telemetry.span("scm.poll", "scm.provider" -> r.provider)(
      if r.allRepos then pollAll(r, p, token) else pollOne(r, p, token)
    )

  /** 出来事を出すのは、この時刻より後のもの（つないだ直後や長く止まった後に、古いマージで自動化が一斉に動かないように）。 */
  private def eventsFrom(now: Instant): Instant = now.minusSeconds(ScmService.EventWindow.toSeconds)

  /** since 以降に更新されたプルリクエストを読み、新しいものと状態の変化（マージ・クローズ）を取り込む. 新しく紐付けた数を返す. */
  private def readPulls(r: RepoRow,
                        p: ScmProvider,
                        token: String,
                        name: String,
                        since: Instant,
                        now: Instant): IO[Int] =
    api.pullsSince(p, r.webUrl, r.apiUrl, name, token, Some(since))
      .flatMap(linkPulls(r, _, _.updatedAt.exists(!_.isBefore(eventsFrom(now)))))

  private def pollFailed(r: RepoRow, e: Throwable): Res[Int] = {
    val limited = ScmService.status(e).contains(429)
    val code = if limited then ErrorCode.ScmRateLimited else ErrorCode.ScmPollFailed
    for {
      _ <- Integrations.called("scm.poll", "error")
      now <- IO.realTimeInstant
      _ <- integ.markPollError(
        r.id,
        ScmService.explain(e),
        ScmService.unauthorized(r, e),
        Option.when(limited)(now.plusSeconds(ScmService.RateLimitWait.toSeconds))
      )
      _ <- Log.report(code, s"${r.id}: ${e.getMessage}", e)
    } yield Left(AppError(if limited then code else ErrorCode.ScmCommitsUnavailable))
  }

  private def pullsFailed(r: RepoRow, failed: List[(String, Throwable)]): IO[Unit] =
    failed.headOption.traverse_ { (_, e) =>
      val which = failed.take(5).map((n, x) => s"$n: ${ScmService.explain(x)}").mkString(" / ")
      // 一括監視では、一部のリポジトリだけ権限が無いこともあるので、続けて断られたときだけトークンの問題とみなす
      val denied = failed.count((_, x) => ScmService.unauthorized(r, x))
      val auth = denied >= (if r.allRepos then ScmService.DeniedPulls else 1)
      Integrations.called("scm.poll.pulls", "error") *>
        integ.markPollError(r.id, s"プルリクエストを読めないリポジトリが ${failed.size} 件あります（$which）", auth) *>
        Log.report(ErrorCode.ScmPullsPollFailed, s"${r.id}: ${failed.size} リポジトリ（$which）", e)
    }

  /**
   * 1 つのリポジトリ. プルリクエストは、どこまで読んだかを持たず毎回 PullWindow の分を読み直す（読めなかった回の分は次の回で拾える.
   * 新しい順の一覧なので、長めにとっても API の回数はほぼ増えない）。確認が PullWindow より長く止まっていたら、その前まで遡る。
   */
  private def pollOne(r: RepoRow, p: ScmProvider, token: String): Res[Int] =
    api.recentCommits(p, r.webUrl, r.apiUrl, r.name, r.branch, token).attempt.flatMap {
      case Left(e) => pollFailed(r, e)
      case Right(cs) =>
        for {
          _ <- Integrations.called("scm.poll", "ok")
          now <- IO.realTimeInstant
          c <- linkAll(r, cs)
          window = now.minusSeconds(ScmService.PullWindow.toSeconds)
          since = r.lastPolledAt.map(eventsFrom).filter(_.isBefore(window)).getOrElse(window)
          ps <- readPulls(r, p, token, r.name, since, now).attempt
          _ <- integ.markPolled(r.id, cs.headOption.map(_.sha))
          _ <- pullsFailed(r, ps.left.toOption.map(r.name -> _).toList)
        } yield Right(c + ps.getOrElse(0))
    }

  /**
   * 一括監視. リポジトリの一覧で更新の日時を見て、前に読んだ後に更新されたものだけ、コミットとプルリクエストを読む.
   * プルリクエストだけの変化で更新の日時が動かないものも拾えるよう、ほかのリポジトリも少しずつ順番に読む.
   * どこまで読んだかはリポジトリごとに持ち、読めなかったものは進めない（次の回でまた読む）.
   */
  private def pollAll(r: RepoRow, p: ScmProvider, token: String): Res[Int] = {
    val listed = for {
      now <- IO.realTimeInstant
      known <- scm.hasCursors(r.id)
      since = Option.when(known)(r.lastPolledAt.map(_.minusSeconds(3600))).flatten
      owner = Option(r.name.trim).filter(_.nonEmpty)
      repos <- api.reposSince(p, r.webUrl, r.apiUrl, owner, token, since)
      quiet = now.minusSeconds(ScmService.PullWindow.toSeconds)
      _ <- scm.seen(r.id, repos.map((n, at) => n -> at.getOrElse(now)), quiet, now)
      pending <- scm.pending(r.id, ScmService.ReposPerPoll)
      others <- scm.stalest(r.id, pending.map(_.name), ScmService.StalestPerPoll)
    } yield pending ++ others
    listed.attempt.flatMap {
      case Left(e) => pollFailed(r, e)
      case Right(todo) =>
        todo.foldLeftM(Polled()) {
          case (st, _) if st.stop.isDefined => IO.pure(st)
          case (st, c) => readRepo(r, p, token, c, st)
        }.flatMap(st =>
          integ.markPolled(r.id, None) *> pullsFailed(r, st.failed.reverse) *>
            st.stop.fold(Integrations.called("scm.poll", "ok").as(Right(st.linked)))(pollFailed(r, _))
        )
    }
  }

  /** 一括監視の途中の結果. failed はプルリクエストを読めなかったリポジトリ、stop は続けても無駄な失敗（回数の上限・認証）. */
  private final case class Polled(linked: Int = 0,
                                  failed: List[(String, Throwable)] = Nil,
                                  stop: Option[Throwable] = None)

  private def readRepo(r: RepoRow, p: ScmProvider, token: String, c: ScmCursor, st: Polled): IO[Polled] = {
    val fatal = (e: Throwable) => ScmService.status(e).exists(s => s == 429 || s == 401)
    IO.realTimeInstant.flatMap { now =>
      // 初めて読むリポジトリでは、最近のコミットだけ出来事を出す
      val emit = (x: ScmCommit) => c.commitsAt.isDefined || !x.at.isBefore(eventsFrom(now))
      val readCommits: IO[Either[Throwable, Int]] =
        if !c.commitsDue then IO.pure(Right(0))
        else
          api.recentCommits(p, r.webUrl, r.apiUrl, c.name, None, token)
            .flatMap(cs => linkAll(r, cs.map(_.copy(repo = Some(c.name))), emit)).flatTap(_ =>
              scm.commitsRead(r.id, c.name, now)
            ).attempt
      val since = c.pullsAt.fold(now.minusSeconds(ScmService.PullWindow.toSeconds))(_.minusSeconds(3600))
      val pulls = readPulls(r, p, token, c.name, since, now).flatTap(_ => scm.pullsRead(r.id, c.name, now)).attempt
      // 続けられなければ Left
      val counted: IO[Either[Throwable, Int]] = readCommits.flatMap {
        case Left(e) if fatal(e) => IO.pure(Left(e))
        // 空のリポジトリなど、コミットを読めないものは読んだことにして、毎回読み直さない
        case Left(e) if ScmService.status(e).exists(s => s >= 400 && s < 500) =>
          scm.commitsRead(r.id, c.name, now).as(Right(0))
        case other => IO.pure(Right(other.getOrElse(0)))
      }
      counted.flatMap {
        case Left(e) => IO.pure(st.copy(stop = Some(e)))
        // トークンにプルリクエストを読む権限が無いときは、残りを試さない（回数を使い切らないように）
        case Right(n) if st.failed.count((_, e) => ScmService.status(e).contains(403)) >= ScmService.DeniedPulls =>
          IO.pure(st.copy(linked = st.linked + n))
        case Right(n) =>
          pulls.flatMap {
            case Right(m) => IO.pure(st.copy(linked = st.linked + n + m))
            case Left(e) if fatal(e) => IO.pure(st.copy(linked = st.linked + n, stop = Some(e)))
            // プルリクエストを使っていないリポジトリは読んだことにし、消えたリポジトリは忘れる（まだあれば、更新されたときに一覧からまた見つかる）
            case Left(e) if ScmService.status(e).contains(404) =>
              (if c.commitsDue then scm.pullsRead(r.id, c.name, now) else scm.forget(r.id, c.name))
                .as(st.copy(linked = st.linked + n))
            case Left(e) => IO.pure(st.copy(linked = st.linked + n, failed = (c.name -> e) :: st.failed))
          }
      }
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
                              errors = List(ScmService.explain(e))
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
          c <- linkAll(r, cs.map(_.copy(repo = Some(n))), _ => false)
          ps <- api.pullsSince(p, r.webUrl, r.apiUrl, n, token, since)
          pl <- linkPulls(r, ps, _ => false)
          bs <- api.branches(p, r.webUrl, r.apiUrl, n, token)
          b <- linkBranches(r, bs)
        } yield st.copy(
          repos = st.repos + 1,
          commits = st.commits + c,
          pulls = st.pulls + pl,
          branches = st.branches + b
        )
        one.handleError(e =>
          st.copy(errors = (st.errors :+ s"$n: ${ScmService.explain(e)}").take(10))
        ).flatTap(x => integ.setBackfill(r.id, x.asJson).whenA((i + 1) % 10 == 0))
      })
    } <* Integrations.called("scm.backfill", "ok")

  /** トークンを登録したリポジトリを5分ごとに確認する（複数ノードでも1つだけが動く）。 */
  def pollLoop: IO[Nothing] =
    Periodic.run(1.minute, 5.minutes, ErrorCode.ScmPollingFailed)(
      lock.exclusive("scm-poll", 4.minutes)(integ.pollableRepos.flatMap(_.traverse_(r =>
        // 応答の遅い相手が 1 つあっても、ほかのリポジトリの確認を止めない
        poll(r).void.timeout(ScmService.PollTimeout)
          .handleErrorWith(e => Log.report(ErrorCode.ScmPollFailed, s"${r.id}: ${ScmApi.failure(e)}", e))
      )))
    )
}

object ScmService {

  /** 初めて読むリポジトリ・1 つのリポジトリの連携で、読むプルリクエストの期間（更新の日時）。 */
  val PullWindow: FiniteDuration = 7.days

  /** 定期の取り込みで、出来事（自動化のトリガー・通知）を出すプルリクエストの期間（更新の日時）。 */
  val EventWindow: FiniteDuration = 1.day

  /** 一括監視の 1 回で読む、更新されたリポジトリの数（残りは次の回）と、順番に読むほかのリポジトリの数。 */
  val ReposPerPoll = 100
  val StalestPerPoll = 10

  /** 一括監視で、プルリクエストを続けて断られたら（403）、残りを試さず、トークンの権限の問題とみなす数。 */
  val DeniedPulls = 3

  /** 1 つの登録（一括監視なら配下のリポジトリの全部）の確認に掛けてよい時間（続きは次の回）. */
  val PollTimeout: FiniteDuration = 10.minutes

  /** 相手の API の回数の上限に当たったとき、次に読むまでの時間。 */
  val RateLimitWait: FiniteDuration = 15.minutes

  /** 相手の API の応答の状態（つながらなかったなどは None）. */
  private def status(e: Throwable): Option[Int] = e match {
    case UnexpectedStatus(s, _, _) => Some(s.code)
    case _ => None
  }

  /** 待っても直らない、認証・権限の失敗か. GitHub の 403 は回数の上限でも返るので、除く（続けば、時間で知らせる）. */
  private def unauthorized(r: RepoRow, e: Throwable): Boolean = status(e) match {
    case Some(401) => true
    case Some(403) => !ScmProvider.parse(r.provider).contains(ScmProvider.GitHub)
    case _ => false
  }

  /** 画面に出す失敗のわけ. */
  private def explain(e: Throwable): String = status(e) match {
    case Some(401) => "認証できませんでした（トークンの期限切れ・失効を確かめてください）"
    case Some(403) => "権限がありません（トークンに読み取りの権限があるか確かめてください）"
    case Some(429) => "API の回数の上限に当たりました（15 分待ってから読みます）"
    case Some(s) => s"HTTP $s が返りました"
    case None => ScmApi.failure(e)
  }
}
