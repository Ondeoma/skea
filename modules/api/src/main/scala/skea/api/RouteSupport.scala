package skea.api

import cats.effect.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import skea.core.*
import skea.db.*
import skea.shared.ReactionReq
import sbirds.http.{Csrf, RouteHelpers}

import java.util.UUID

trait RouteSupport extends RouteHelpers {
  protected def sessions: SessionAuth
  protected def access: ProjectAccess

  protected def bodyInvalid: sbirds.shared.ErrorCode = ErrorCode.RequestBodyInvalid

  override protected def uploadCodes: sbirds.http.TempUpload.Codes =
    sbirds.http.TempUpload.Codes(ErrorCode.UploadNotMultipart, ErrorCode.UploadFileMissing, ErrorCode.UploadTooLarge)

  /** POST だが読み取りだけの API（本文で条件を送るもの）。 */
  private val readOnlyPosts = Set("/api/tasks/lookup")
  private def readOnlyPost(req: Request[IO]): Boolean = req.method == Method.POST &&
    readOnlyPosts.contains(req.pathInfo.renderString)

  private val safeMethods = Set(Method.GET, Method.HEAD, Method.OPTIONS)

  /**
   * Cookie のセッションでの更新系の要求が、別のサイトから送られたものでないか（CSRF 対策）。
   * ブラウザが付ける Origin（なければ Referer）と Sec-Fetch-Site を PUBLIC_URL と照らす。開発中（DEV_LOGIN）は http の localhost も許す。
   */
  private lazy val csrf =
    Csrf.Policy(sessions.publicUrl, devLocalhost = sessions.devLogin)

  /** ログインしていなければ 401。更新系の要求を read スコープのキーで送ったら 403。 */
  protected def authed(req: Request[IO])(f: AuthSession => IO[Response[IO]]): IO[Response[IO]] =
    sessions.fromRequest(req).flatMap {
      case None => err(ErrorCode.NotLoggedIn)
      case Some(s) =>
        // 操作したユーザーを、トレース（スパンの属性）とこの中のログに載せる
        withUser(s.user.id, s.user.name) {
          if s.isSession && Csrf.foreign(req, csrf) then err(ErrorCode.CrossSiteRequest)
          else if !s.canWrite && !safeMethods.contains(req.method) && !readOnlyPost(req) then
            err(ErrorCode.ApiKeyNeedsWrite)
          else f(s)
        }
    }

  /** リアクションの絵文字（付けるときは本文の emoji、外すときは ?emoji=）。 */
  protected def reactionEmoji(req: Request[IO], on: Boolean): IO[Option[String]] =
    if on then req.as[ReactionReq].attempt.map(_.toOption.map(_.emoji)) else IO.pure(param(req, "emoji"))

  /** システム管理者のみ（APIキーは admin スコープが必要）。 */
  protected def admin(req: Request[IO])(f: AuthSession => IO[Response[IO]]): IO[Response[IO]] =
    authed(req)(s => if s.canAdmin then f(s) else err(ErrorCode.AdminOnly))

  /** Cookie のセッションのみ（APIキーの発行など）。 */
  protected def sessionOnly(req: Request[IO])(f: AuthSession => IO[Response[IO]]): IO[Response[IO]] =
    authed(req)(s => if s.isSession then f(s) else err(ErrorCode.SessionOnly))

  /** プロジェクトの権限を確認してから処理する。 */
  protected def withProject(req: Request[IO],
                            pid: UUID,
                            need: Role)(f: (AuthSession, Role) => IO[Response[IO]]): IO[Response[IO]] =
    authed(req)(s => respond(access.project(s, pid, need))(r => f(s, r)))

  /** タスクの権限を確認してから処理する。 */
  protected def withTask(req: Request[IO],
                         id: String,
                         need: Role)(f: (AuthSession, TaskCore, Role) => IO[Response[IO]]): IO[Response[IO]] =
    authed(req)(s =>
      respond(access.task(s, id, need))((t, r) => f(s, t, r))
    )

}
