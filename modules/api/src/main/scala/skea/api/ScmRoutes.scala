package skea.api

import cats.effect.IO
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import sbirds.auth.Crypto
import skea.core.*
import skea.db.*
import skea.integrations.*
import skea.shared.*

import java.util.UUID

/** ソースコード管理との連携. プロジェクトごとの連携（プロジェクトの管理者）と、全プロジェクト共通の接続（システム管理者）. */
final class ScmRoutes(integ: IntegrationStore,
                      store: ScmStore,
                      projects: ProjectStore,
                      activity: ActivityStore,
                      scm: ScmService,
                      val sessions: SessionAuth,
                      val access: ProjectAccess,
                      cfg: ApiConfig) extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "projects" / UuidVar(pid) / "repos" => getProjectRepos(req, pid)
    case req @ POST -> Root / "api" / "projects" / UuidVar(pid) / "repos" => postProjectRepos(req, pid)
    case req @ PUT -> Root / "api" / "repos" / UuidVar(id) => putRepo(req, id)
    case req @ DELETE -> Root / "api" / "repos" / UuidVar(id) => deleteRepo(req, id)
    case req @ POST -> Root / "api" / "repos" / UuidVar(id) / "poll" => postRepoPoll(req, id)
    case req @ POST -> Root / "api" / "repos" / UuidVar(id) / "backfill" => postRepoBackfill(req, id)
    case req @ POST -> Root / "api" / "repos" / UuidVar(id) / "secret" => postRepoSecret(req, id)
    case req @ POST -> Root / "api" / "repos" / UuidVar(id) / "hook" => postRepoHook(req, id)
    case req @ POST -> Root / "hooks" / "scm" / UuidVar(id) => postHooksScm(req, id)
    // ---------------------------------------------------------------- 全プロジェクト共通の接続
    case req @ GET -> Root / "api" / "projects" / UuidVar(pid) / "scm" => getProjectScm(req, pid)
    case req @ PUT -> Root / "api" / "projects" / UuidVar(pid) / "scm" => putProjectScm(req, pid)
    case req @ GET -> Root / "api" / "admin" / "scm" => getAdminScm(req)
    case req @ GET -> Root / "api" / "admin" / "scm" / "alerts" => getAdminAlerts(req)
    case req @ POST -> Root / "api" / "admin" / "scm" / "repos" => postAdminRepos(req)
    case req @ PUT -> Root / "api" / "admin" / "scm" / "projects" => putAdminProjects(req)
    case req @ PUT -> Root / "api" / "admin" / "scm" / "projects" / UuidVar(pid) / "keys" => putAdminKeys(req, pid)
    case req @ POST -> Root / "api" / "admin" / "scm" / "repos" / UuidVar(id) / "share" => postShare(req, id)
    case req @ POST -> Root / "api" / "admin" / "scm" / "repos" / UuidVar(id) / "unshare" => postUnshare(req, id)
  }

  /** プロジェクトの連携ならその管理者、共通の接続ならシステム管理者だけ（ほかの人には、あることも知らせない）. */
  private def withRepo(req: Request[IO], id: UUID)(f: (AuthSession, RepoRow) => IO[Response[IO]]): IO[Response[IO]] =
    authed(req)(s =>
      integ.repo(id).flatMap {
        case Some(r) if r.projectId.isDefined =>
          respond(access.project(s, r.projectId.get, Role.Admin))(_ => f(s, r))
        case Some(r) if s.canAdmin => f(s, r)
        case _ => err(ErrorCode.ItemNotFound, "リポジトリが見つかりません")
      }
    )

  /** 監査の記録の対象. */
  private def target(r: RepoRow): UUID = r.projectId.getOrElse(r.id)

  /** 署名の秘密は、作ったとき・作り直したとき（shown）だけ返す. */
  private def repoDto(r: RepoRow, shown: Option[String] = None): RepoDto =
    RepoDto(
      r.id,
      r.provider,
      r.name,
      r.webUrl,
      r.apiUrl,
      r.branch,
      hookUrl(r),
      shown,
      r.hasToken,
      r.lastPolledAt,
      r.allRepos,
      r.secret.isDefined,
      r.backfill.flatMap(_.as[RepoBackfillDto].toOption),
      r.hookRegisteredAt,
      r.hookError,
      r.lastHookAt,
      r.lastError,
      r.lastErrorAt
    )

  private def getProjectRepos(req: Request[IO], pid: UUID): IO[Response[IO]] =
    withProject(req, pid, Role.View)((_, r) =>
      integ.repos(pid).flatMap(rs =>
        Ok(rs.map(repoDto(_)))
      )
    )

  private def postProjectRepos(req: Request[IO], pid: UUID): IO[Response[IO]] =
    withProject(req, pid, Role.Admin)((s, _) => create(req, s, Some(pid)))

  /** 作る（pid が無ければ共通の接続）. */
  private def create(req: Request[IO], s: AuthSession, pid: Option[UUID]): IO[Response[IO]] =
    body[RepoReq](req)(r =>
      checked(r) match {
        case Left(e) => err(e)
        case Right(ok) =>
          val secret = Crypto.randomToken(24)
          free(pid, None, ok) {
            integ.createRepo(pid, ok, secret, r.token.filter(_.trim.nonEmpty)).flatMap(id =>
              activity.auditBy(
                s,
                "repo.create",
                pid.getOrElse(id),
                Json.obj("name" -> ok.name.asJson, "shared" -> pid.isEmpty.asJson)
              ) *> integ.repo(id).flatMap(x => Created(x.map(repoDto(_, Some(secret)))))
            )
          }
      }
    )

  private def checked(r: RepoReq): Either[ErrorCode, RepoReq] =
    ScmProvider.parse(r.provider) match {
      case None => Left(ErrorCode.ScmProviderInvalid)
      case Some(_) if (r.name.trim.isEmpty && !r.allRepos.contains(true)) || !Urls.isHttp(r.webUrl) =>
        Left(ErrorCode.ScmRepoNameAndUrlRequired)
      case Some(_) if r.apiUrl.exists(u => u.trim.nonEmpty && !Urls.isHttp(u)) => Left(ErrorCode.ScmApiUrlInvalid)
      case Some(p) => Right(r.copy(provider = p.asString, name = r.name.trim))
    }

  /** 共通の接続どうしで、見る範囲が重ならないことを確かめてから行う（プロジェクトの連携なら確かめない）. */
  private def free(pid: Option[UUID], self: Option[UUID], r: RepoReq)(f: => IO[Response[IO]]): IO[Response[IO]] =
    if pid.isDefined then f
    else
      integ.sharedRepos.flatMap(rs =>
        if rs.exists(x => !self.contains(x.id) && ScmTargets.overlaps(x, r)) then err(ErrorCode.ScmSharedOverlap) else f
      )

  private def putRepo(req: Request[IO], id: UUID): IO[Response[IO]] =
    withRepo(req, id)((s, old) =>
      body[RepoReq](req)(r =>
        checked(r) match {
          case Left(e) => err(e)
          case Right(ok) =>
            // 送り先（プロバイダ・URL）を変えたら、保存してあるトークンは捨てる（別のサーバーへトークンを送らせない）
            val moved = old.provider != ok.provider || old.webUrl != r.webUrl ||
              old.apiUrl.filter(_.trim.nonEmpty) != r.apiUrl.filter(_.trim.nonEmpty)
            val newToken = r.token.filter(_.trim.nonEmpty)
            free(old.projectId, Some(id), ok) {
              integ.updateRepo(id, ok, newToken, r.token.contains("") || (moved && newToken.isEmpty)) *>
                store.forgetAll(id).whenA(moved || old.name != ok.name || !ok.allRepos.contains(old.allRepos)) *>
                activity.auditBy(s, "repo.update", target(old)) *> NoContent()
            }
        }
      )
    )

  private def deleteRepo(req: Request[IO], id: UUID): IO[Response[IO]] =
    withRepo(req, id)((s, r) =>
      integ.deleteRepo(id) *> activity.auditBy(s, "repo.delete", target(r)) *> NoContent()
    )

  private def postRepoPoll(req: Request[IO], id: UUID): IO[Response[IO]] =
    withRepo(req, id)((_, r) =>
      respond(scm.poll(r))(n => Ok(Json.obj("linked" -> n.asJson)))
    )

  /** 過去の分（コミット・プルリクエスト・ブランチ）の取り込みを裏で始める. 進み具合はリポジトリの一覧の backfill で見る. */
  private def postRepoBackfill(req: Request[IO], id: UUID): IO[Response[IO]] =
    withRepo(req, id)((s, r) =>
      body[RepoBackfillReq](req)(b =>
        b.since.map(_.trim).filter(_.nonEmpty).traverse(d =>
          scala.util.Try(java.time.LocalDate.parse(d)).toOption
        ) match {
          case None => err(ErrorCode.ScmBackfillSinceInvalid)
          case Some(since) =>
            respond(scm.startBackfill(r, since))(st =>
              activity.auditBy(
                s,
                "repo.backfill",
                target(r),
                Json.obj("repo" -> r.id.asJson, "since" -> st.since.asJson)
              ) *>
                Accepted(st)
            )
        }
      )
    )

  /**
   * 秘密の値を作り直す（新しい値は、この応答でだけ返す）. 画面から Webhook を登録してあれば、相手の Webhook の秘密の値も合わせる（失敗しても作り直しは止めず、
   * わけはリポジトリの hookError に残す）.
   */
  private def postRepoSecret(req: Request[IO], id: UUID): IO[Response[IO]] =
    withRepo(req, id)((s, r) => {
      val secret = Crypto.randomToken(24)
      integ.resetRepoSecret(id, secret) *> activity.auditBy(s, "repo.secret_reset", target(r)) *>
        IO.whenA(r.hookRegisteredAt.isDefined && r.hasToken)(
          integ.repo(id).flatMap(_.traverse_(x => scm.registerHook(x, hookUrl(x)).void))
        ) *>
        integ.repo(id).flatMap(x => Ok(x.map(repoDto(_, Some(secret)))))
    })

  /** 相手のサービスに Webhook を API で登録する（同じ URL があれば上書き）. トークンに Webhook を書く権限が要る. */
  private def postRepoHook(req: Request[IO], id: UUID): IO[Response[IO]] =
    withRepo(req, id)((s, r) =>
      respond(scm.registerHook(r, hookUrl(r)))(res =>
        activity.auditBy(s, "repo.hook_registered", target(r)) *>
          integ.repo(id).flatMap(x =>
            Ok(x.map(y => RepoHookDto(res.created, res.updated, res.failed, repoDto(y))))
          )
      )
    )

  private def hookUrl(r: RepoRow): String = s"${cfg.publicUrl}/hooks/scm/${r.id}"

  private def postHooksScm(req: Request[IO], id: UUID): IO[Response[IO]] =
    req.body.compile.to(Array).flatMap(b =>
      respond(scm.receive(id, req.headers, b))(n => Ok(Json.obj("linked" -> n.asJson)))
    )

  // ---------------------------------------------------------------- 全プロジェクト共通の接続

  private def getProjectScm(req: Request[IO], pid: UUID): IO[Response[IO]] =
    withProject(req, pid, Role.Admin)((_, _) =>
      (store.usage(pid), integ.sharedRepos, store.keys(pid)).flatMapN((u, rs, keys) =>
        Ok(ProjectScmDto(
          u,
          rs.map(r =>
            SharedRepoDto(r.provider, r.name, r.webUrl, r.allRepos, r.lastPolledAt, r.lastHookAt, r.lastError.isDefined)
          ),
          keys
        ))
      )
    )

  private def putProjectScm(req: Request[IO], pid: UUID): IO[Response[IO]] =
    withProject(req, pid, Role.Admin)((s, _) => body[ScmUsage](req)(u => setUsages(s, List(ProjectScmReq(pid, u)))))

  /** 使い方を保存する（変わったものだけ書き、記録する）. */
  private def setUsages(s: AuthSession, rs: List[ProjectScmReq]): IO[Response[IO]] =
    rs.traverse(r => ScmUsage.clean(r.usage).map(r.projectId -> _)) match {
      case None => err(ErrorCode.ScmUsageInvalid)
      case Some(us) =>
        store.usages.flatMap(now =>
          us.filter((pid, u) => now.getOrElse(pid, ScmUsage.default) != u).traverse_((pid, u) =>
            store.setUsage(pid, u) *> activity.auditBy(s, "project.scm_usage", pid, u.asJson)
          )
        ) *> NoContent()
    }

  private def getAdminScm(req: Request[IO]): IO[Response[IO]] =
    admin(req)(s =>
      (
        integ.sharedRepos,
        store.linkCounts,
        projects.adminList(s).map(_.filterNot(_.archived)),
        store.usages,
        store.allKeys,
        integ.ownRepos
      )
        .flatMapN { (rs, counts, ps, usages, keys, own) =>
          val ownCount = own.flatMap(_.projectId).groupMapReduce(identity)(_ => 1)(_ + _)
          Ok(AdminScmDto(
            rs.map { r =>
              val (tasks, ps) = counts.getOrElse(r.id, (0, 0))
              AdminRepoDto(repoDto(r), tasks, ps)
            },
            ps.map(p =>
              AdminScmProjectDto(
                p.id,
                p.key,
                p.name,
                usages.getOrElse(p.id, ScmUsage.default),
                keys.getOrElse(p.id, Nil),
                ownCount.getOrElse(p.id, 0),
                p.visible
              )
            )
          ))
        }
    )

  /** 取得が止まっている連携（プロジェクトごとの連携も. 管理者の画面の帯）. */
  private def getAdminAlerts(req: Request[IO]): IO[Response[IO]] = admin(req)(_ => store.alerts.flatMap(Ok(_)))

  private def postAdminRepos(req: Request[IO]): IO[Response[IO]] = admin(req)(s => create(req, s, None))

  private def putAdminProjects(req: Request[IO]): IO[Response[IO]] =
    admin(req)(s =>
      body[List[ProjectScmReq]](req)(rs =>
        projects.adminList(s).map(_.map(_.id).toSet).flatMap(ids =>
          if rs.forall(r => ids(r.projectId)) then setUsages(s, rs) else err(ErrorCode.ProjectNotFound)
        )
      )
    )

  /** 共通の接続でフィールドの値から探す、移行元のキーを登録する（置き換え）. すでに結び付いたものは変えない. */
  private def putAdminKeys(req: Request[IO], pid: UUID): IO[Response[IO]] =
    admin(req)(s =>
      body[ScmKeys](req)(r =>
        (projects.find(pid), store.keys(pid)).flatMapN((p, now) =>
          (p, ScmKeys.clean(r)) match {
            case (None, _) => err(ErrorCode.ProjectNotFound)
            case (_, None) => err(ErrorCode.ScmKeysInvalid)
            case (_, Some(k)) =>
              (store.setKeys(pid, k.keys) *> activity.auditBy(s, "project.scm_keys", pid, k.asJson))
                .whenA(k.keys != now) *> NoContent()
          }
        )
      )
    )

  /** プロジェクトの連携を共通の接続にする. ID が変わらないので、Webhook の URL・秘密の値・トークン・結び付いたものはそのまま残る. */
  private def postShare(req: Request[IO], id: UUID): IO[Response[IO]] =
    admin(req)(s =>
      integ.repo(id).flatMap {
        case Some(r) if r.projectId.isDefined =>
          integ.sharedRepos.flatMap(rs =>
            if rs.exists(ScmTargets.overlaps(_, r)) then err(ErrorCode.ScmSharedOverlap)
            else
              integ.setRepoProject(id, None) *>
                activity.auditBy(s, "repo.share", id, Json.obj("from" -> r.projectId.asJson)) *> NoContent()
          )
        case _ => err(ErrorCode.ItemNotFound, "リポジトリが見つかりません")
      }
    )

  /** 共通の接続を、1 つのプロジェクトの連携に戻す. */
  private def postUnshare(req: Request[IO], id: UUID): IO[Response[IO]] =
    admin(req)(s =>
      body[UnshareRepoReq](req)(u =>
        (integ.repo(id), projects.find(u.projectId)).flatMapN {
          case (Some(r), Some(_)) if r.shared =>
            integ.setRepoProject(id, Some(u.projectId)) *>
              activity.auditBy(s, "repo.unshare", id, Json.obj("to" -> u.projectId.asJson)) *> NoContent()
          case (_, None) => err(ErrorCode.ProjectNotFound)
          case _ => err(ErrorCode.ItemNotFound, "リポジトリが見つかりません")
        }
      )
    )
}
