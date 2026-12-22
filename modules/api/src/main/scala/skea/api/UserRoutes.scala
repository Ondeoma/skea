package skea.api

import cats.effect.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import sbirds.auth.{Crypto, IdpDirectory}
import sbirds.db.IdpRevokeSql
import sbirds.http.AvatarSync
import sbirds.shared.LibErrorCode
import skea.auth.ApiKeys
import skea.core.*
import skea.db.*
import skea.shared.*

import cats.syntax.all.*
import sbirds.storage.BlobStore

import java.time.Instant
import java.util.UUID

/** 自分の情報・APIキー・通知の設定、ユーザーの一覧、管理画面（ユーザー・エージェント専用アカウント・監査ログ）。 */
final class UserRoutes(users: UserStore,
                       projects: ProjectStore,
                       activity: ActivityStore,
                       blobs: Option[BlobStore],
                       emoji: EmojiStore,
                       idp: IdpDirectory,
                       val sessions: SessionAuth,
                       val access: ProjectAccess,
                       avatarSync: AvatarSync = AvatarSync.none) extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "me" => getMe(req)
    case req @ PATCH -> Root / "api" / "me" => patchMe(req)
    case req @ GET -> Root / "api" / "me" / "notify-prefs" => getMeNotifyPrefs(req)
    case req @ PUT -> Root / "api" / "me" / "notify-prefs" => putMeNotifyPrefs(req)
    case req @ GET -> Root / "api" / "me" / "api-keys" => getMeApiKeys(req)
    case req @ POST -> Root / "api" / "me" / "api-keys" => postMeApiKeys(req)
    case req @ DELETE -> Root / "api" / "me" / "api-keys" / UuidVar(id) => deleteMeApiKey(req, id)
    case req @ POST -> Root / "api" / "me" / "avatar" => postMeAvatar(req)
    case req @ DELETE -> Root / "api" / "me" / "avatar" => deleteMeAvatar(req)
    case req @ GET -> Root / "api" / "users" / UuidVar(id) / "avatar" => getUserAvatar(req, id)
    case req @ GET -> Root / "api" / "emoji" => getEmoji(req)
    case req @ POST -> Root / "api" / "emoji" => postEmoji(req)
    case req @ DELETE -> Root / "api" / "emoji" / name => deleteEmoji(req, name)
    case req @ GET -> Root / "api" / "emoji" / name / "image" => getEmojiImage(req, name)
    case req @ GET -> Root / "api" / "users" => getUsers(req)
    case req @ GET -> Root / "api" / "admin" / "users" => getAdminUsers(req)
    case req @ PATCH -> Root / "api" / "admin" / "users" / UuidVar(id) => patchAdminUser(req, id)
    case req @ GET -> Root / "api" / "admin" / "agents" => getAdminAgents(req)
    case req @ POST -> Root / "api" / "admin" / "agents" => postAdminAgents(req)
    case req @ PATCH -> Root / "api" / "admin" / "agents" / UuidVar(id) => patchAdminAgent(req, id)
    case req @ POST -> Root / "api" / "admin" / "agents" / UuidVar(id) / "keys" => postAdminAgentKeys(req, id)
    case req @ DELETE -> Root / "api" / "admin" / "agents" / UuidVar(id) / "keys" / UuidVar(kid) =>
      deleteAdminAgentKey(req, id, kid)
    case req @ GET -> Root / "api" / "admin" / "audit" => getAdminAudit(req)
  }

  /** 保存した画像（アイコン・カスタム絵文字）を返す。種類は登録した画像の種類だけ（ほかは PNG として返す）。 */
  private def image(store: BlobStore, key: String, ct: Option[String]): IO[Response[IO]] =
    store.get(key).flatMap {
      case None => err(ErrorCode.ImageNotFound)
      case Some((meta, bytes)) =>
        IO.pure(UserRoutes.imageResponse(ct.getOrElse(meta.contentType), bytes, meta.size))
    }
  private val avatarMaxBytes = 2L * 1024 * 1024

  /** アイコンを差し替える（前の画像は消す）。 */
  private def replaceAvatar(uid: UUID, key: Option[String]): IO[Unit] = {
    val url = key.map(_ => s"/api/users/$uid/avatar?v=${Crypto.randomToken(6)}")
    users.setAvatar(uid, key, url).flatMap(_.traverse_(old => blobs.traverse_(_.delete(old).handleError(_ => ()))))
  }

  private def me(s: AuthSession): MeDto =
    MeDto(
      s.user.id,
      s.user.name,
      s.user.email,
      s.user.avatarUrl,
      s.isAdmin,
      s.user.timezone,
      s.viaString,
      s.scopeStrings,
      avatarSynced = avatarSync.enabled
    )

  /**
   * APIキーを発行する（個人設定の自分のキー・管理画面のエージェント専用アカウントのキーで共通）。owner はキーの持ち主。
   * adminDenied: admin スコープを求められたときに返す応答（None なら許す）。平文のキーはこの応答でだけ返す。
   */
  private def issueKey(owner: AuthSession,
                       r: CreateApiKeyReq,
                       adminDenied: Option[IO[Response[IO]]])(audit: ApiKeyDto => IO[Unit]): IO[Response[IO]] = {
    val scopes = r.scopes.map(_.trim.toLowerCase).distinct
    if r.name.trim.isEmpty then err(ErrorCode.NameRequired)
    else if scopes.isEmpty || !scopes.forall(ApiScope.all.contains) then
      err(ErrorCode.ApiKeyScopeInvalid)
    else if scopes.contains(ApiScope.Admin) && adminDenied.isDefined then adminDenied.get
    // admin スコープの入口（プロジェクトの削除など）はプロジェクトの絞り込みを見ないので、併用させない
    else if scopes.contains(ApiScope.Admin) && r.projectIds.exists(_.nonEmpty) then
      err(ErrorCode.ApiKeyAdminWithProjects)
    else
      projects.visible(owner).flatMap { vis =>
        val ps = r.projectIds.map(_.distinct.filter(vis.contains)).filter(_.nonEmpty)
        if r.projectIds.exists(_.nonEmpty) && ps.isEmpty then err(ErrorCode.ApiKeyProjectRequired)
        else {
          val (key, prefix) = ApiKeys.generate()
          val exp = r.expiresInDays.filter(_ > 0).map(d => Instant.now().plusSeconds(d.toLong * 86400))
          users.createKey(owner.user.id, r.name.trim, prefix, Crypto.sha256(key), scopes, ps, exp).flatMap(info =>
            audit(info) *> Created(CreatedApiKeyDto(key, info))
          )
        }
      }
  }

  /** 管理画面のエージェント専用アカウントの操作（管理者・画面からのみ。APIキーでは管理できない）。 */
  private def agentAdmin(req: Request[IO])(f: AuthSession => IO[Response[IO]]): IO[Response[IO]] =
    admin(req)(s => if s.isSession then f(s) else err(ErrorCode.SessionOnly))

  /** id がエージェント専用アカウントのときだけ処理する（ほかのユーザーは 404）。 */
  private def withAgent(id: UUID)(f: => IO[Response[IO]]): IO[Response[IO]] =
    users.isAgent(id).ifM(f, err(ErrorCode.AgentAccountNotFound))

  /** エージェント（どこかのプロジェクトのメンバー）か管理者だけが処理できる（ヘルプデスクの"ユーザ"・ゲストは 403）。 */
  private def agentsOnly(s: AuthSession)(f: => IO[Response[IO]]): IO[Response[IO]] =
    (if s.isAdmin then IO.pure(true) else projects.visible(s).map(_.nonEmpty)).ifM(f, err(ErrorCode.AgentsOnly))

  private def getMe(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s => sessions.appNames(req).flatMap(n => Ok(me(s).copy(appNames = n))))

  private def patchMe(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s =>
      body[UpdateMeReq](req)(r =>
        if r.timezone.exists(tz => scala.util.Try(java.time.ZoneId.of(tz)).isFailure) then
          err(ErrorCode.TimezoneInvalid)
        else
          r.name.traverse(AgentAccounts.validName) match {
            case Left(m) => err(ErrorCode.InvalidInput, m)
            case Right(n) if n.forall(_ == s.user.name) => users.updateMe(s.user.id, None, r.timezone) *> NoContent()
            // 表示名を変えられるのはエージェントだけ（窓口の"ユーザ"・ゲストがほかの人の名前を名乗れないように）
            case Right(name) => agentsOnly(s)(users.updateMe(s.user.id, name, r.timezone) *> NoContent())
          }
      )
    )

  private def getMeNotifyPrefs(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s => users.notifyPrefs(s.user.id).flatMap(Ok(_)))

  private def putMeNotifyPrefs(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s => body[List[NotifyPrefDto]](req)(ps => users.setNotifyPrefs(s.user.id, ps) *> NoContent()))

  private def getMeApiKeys(req: Request[IO]): IO[Response[IO]] =
    sessionOnly(req)(s => users.keys(s.user.id).flatMap(Ok(_)))

  private def postMeApiKeys(req: Request[IO]): IO[Response[IO]] =
    sessionOnly(req)(s =>
      body[CreateApiKeyReq](req)(r =>
        issueKey(s, r, Option.when(!s.isAdmin)(err(ErrorCode.ApiKeyAdminScopeAdminOnly)))(info =>
          activity.audit(
            Some(s.user.id),
            "web",
            "api_key.create",
            Some(info.id.toString),
            Json.obj("name" -> info.name.asJson, "scopes" -> info.scopes.asJson)
          )
        )
      )
    )

  private def deleteMeApiKey(req: Request[IO], id: UUID): IO[Response[IO]] =
    sessionOnly(req)(s =>
      users.revokeKey(s.user.id, id).flatMap {
        case true => activity.audit(Some(s.user.id), "web", "api_key.revoke", Some(id.toString), Json.obj()) *>
            NoContent()
        case false => err(ErrorCode.ApiKeyNotFound)
      }
    )

  private def postMeAvatar(req: Request[IO]): IO[Response[IO]] =
    sessionOnly(req)(s =>
      if synced(s) then avatarUpload(req)((path, ct) => uploadToIdp(s, path, ct))
      else
        blobs match {
          case None => err(ErrorCode.ImageStorageNotConfigured)
          case Some(store) =>
            avatarUpload(req) { (path, ct) =>
              val key = s"avatars/${s.user.id}/${UUID.randomUUID()}"
              store.put(key, path, ct) *> replaceAvatar(s.user.id, Some(key)) *> avatarUrlResponse(s.user.id)
            }
        }
    )

  private def deleteMeAvatar(req: Request[IO]): IO[Response[IO]] =
    sessionOnly(req)(s =>
      if synced(s) then
        avatarSync.remove(s.user.sub).flatMap {
          case Left(e) => err(LibErrorCode.AvatarSyncUploadFailed, e)
          case Right(_) => IO.realTimeInstant.flatMap(users.bustIdpAvatar(s.user.id, _)) *> NoContent()
        }
      else replaceAvatar(s.user.id, None) *> NoContent()
    )

  /** アイコンの画像を受け取り、大きさ・種類（先頭のバイトで決める）を確かめて f に渡す。 */
  private def avatarUpload(req: Request[IO])(f: (fs2.io.file.Path, String) => IO[Response[IO]]): IO[Response[IO]] =
    withUpload(req, avatarMaxBytes)(up => uploadedImage(up, ErrorCode.ImageTypeInvalid)(ct => f(up.path, ct)))

  /**
   * アイコンを sruru と連携するか. 開発用のログインの人は sruru にいないので、連携中でも今までどおりここに保存する
   * （開発用のログインは OIDC を使わないときだけで、そのときは連携しないため、実際には起きない）。
   */
  private def synced(s: AuthSession): Boolean =
    avatarSync.enabled && !s.user.sub.startsWith(IdpRevokeSql.DevPrefix)

  /** 連携中のアイコンの登録: 画像は sruru に送り、ここには保存しない（保存してあるアイコンもそのまま）。表示は IdP のアイコンの版を付け直す。 */
  private def uploadToIdp(s: AuthSession, path: fs2.io.file.Path, ct: String): IO[Response[IO]] =
    fs2.io.file.Files[IO].readAll(path).compile.to(Array).flatMap(bytes =>
      avatarSync.upload(s.user.sub, bytes, ct).flatMap {
        case Left(e) => err(LibErrorCode.AvatarSyncUploadFailed, e)
        case Right(_) => IO.realTimeInstant.flatMap(users.bustIdpAvatar(s.user.id, _)) *> avatarUrlResponse(s.user.id)
      }
    )

  private def avatarUrlResponse(uid: UUID): IO[Response[IO]] =
    users.find(uid).flatMap(u => Ok(Json.obj("avatarUrl" -> u.flatMap(_.avatarUrl).asJson)))

  private def getUserAvatar(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req)(_ =>
      (users.avatarKey(id), IO.pure(blobs)).tupled.flatMap {
        case (Some(key), Some(store)) => image(store, key, None)
        case _ => err(ErrorCode.ImageNotRegistered)
      }
    )

  private def getEmoji(req: Request[IO]): IO[Response[IO]] =
    authed(req)(_ => emoji.list.flatMap(Ok(_)))

  private def postEmoji(req: Request[IO]): IO[Response[IO]] =
    sessionOnly(req)(s =>
      agentsOnly(s)((blobs, param(req, "name").map(_.toLowerCase)) match {
        case (None, _) => err(ErrorCode.ImageStorageNotConfigured)
        case (_, n) if !n.exists(_.matches("^[a-z0-9_+-]{2,32}$")) =>
          err(ErrorCode.EmojiNameInvalid)
        case (Some(store), Some(name)) =>
          withUpload(req, 512L * 1024)(up =>
            uploadedImage(up, ErrorCode.ImageTypeInvalid) { ct =>
              val key = s"emoji/$name-${UUID.randomUUID()}"
              store.put(key, up.path, ct) *> emoji.create(name, key, ct, s.user.id).flatMap {
                case EmojiCreate.Created => Created(CustomEmojiDto(name, CustomEmoji.url(name), Some(s.user.name)))
                case EmojiCreate.NameTaken => store.delete(key).handleError(_ => ()) *>
                    err(ErrorCode.EmojiNameTaken, s"「:$name:」はすでにあります")
                case EmojiCreate.TooMany => store.delete(key).handleError(_ => ()) *> err(ErrorCode.EmojiTooMany)
              }
            }
          )
        case _ => err(ErrorCode.EmojiNameRequired)
      })
    )

  private def deleteEmoji(req: Request[IO], name: String): IO[Response[IO]] =
    sessionOnly(req)(s =>
      emoji.find(name).flatMap {
        case None => err(ErrorCode.EmojiNotFound)
        case Some(e) if !e.createdBy.contains(s.user.id) && !s.isAdmin => err(ErrorCode.EmojiDeleteForbidden)
        case Some(e) => emoji.delete(name) *> blobs.traverse_(_.delete(e.s3Key).handleError(_ => ())) *> NoContent()
      }
    )

  private def getEmojiImage(req: Request[IO], name: String): IO[Response[IO]] =
    authed(req)(_ =>
      (emoji.find(name), IO.pure(blobs)).tupled.flatMap {
        case (Some(e), Some(store)) => image(store, e.s3Key, Some(e.contentType))
        case _ => err(ErrorCode.EmojiNotFound)
      }
    )

  /**
   * ユーザーの候補（メンション・担当者・メンバーの追加）。エージェントとして参加しているプロジェクトがある人だけに返す
   * （ヘルプデスクの"ユーザ"・ゲストには社内の名簿を見せない）。メールアドレスでの一致は、管理者・プロジェクトの管理者だけ。
   */
  private def getUsers(req: Request[IO]): IO[Response[IO]] =
    authed(req) { s =>
      projects.visible(s).flatMap { vis =>
        if vis.isEmpty then Ok(List.empty[UserBrief])
        else {
          val q = param(req, "q")
          val byEmail = s.isAdmin || vis.values.exists(_ >= Role.Admin)
          // IdP にいて、まだ skea にログインしたことのない人も候補に出す（先に登録して、ほかのユーザーと同じに扱う）
          q.traverse_(idp.preload(_)(users.preRegister)) *>
            users.list(q, includeDisabled = false, intParam(req, "limit", 50, 500), byEmail).flatMap(us =>
              Ok(us.map(u => UserBrief(u.id, u.name, u.avatarUrl)))
            )
        }
      }
    }

  private def getAdminUsers(req: Request[IO]): IO[Response[IO]] =
    admin(req)(_ => users.list(param(req, "q"), includeDisabled = true, 2000).flatMap(Ok(_)))

  private def patchAdminUser(req: Request[IO], id: UUID): IO[Response[IO]] =
    admin(req)(s =>
      body[UpdateUserReq](req) { r =>
        if id == s.user.id && (r.isAdmin.contains(false) || r.disabled.contains(true)) then
          err(ErrorCode.AdminSelfDemote)
        else
          users.update(id, r.isAdmin, r.disabled).flatMap {
            case true => activity.audit(Some(s.user.id), s.viaString, "user.update", Some(id.toString), r.asJson) *>
                NoContent()
            case false => err(ErrorCode.UserNotFound)
          }
      }
    )

  private def getAdminAgents(req: Request[IO]): IO[Response[IO]] =
    agentAdmin(req)(_ => users.agents.flatMap(Ok(_)))

  private def postAdminAgents(req: Request[IO]): IO[Response[IO]] =
    agentAdmin(req)(s =>
      body[CreateAgentReq](req)(r =>
        AgentAccounts.validName(r.name) match {
          case Left(m) => err(ErrorCode.InvalidInput, m)
          case Right(name) =>
            users.createAgent(name).flatTap(id =>
              activity.auditBy(s, "agent.create", id, Json.obj("name" -> name.asJson))
            ).flatMap(id =>
              users.agents.flatMap(as =>
                as.find(_.id == id).fold(err(ErrorCode.AgentAccountNotFound))(Created(_))
              )
            )
        }
      )
    )

  private def patchAdminAgent(req: Request[IO], id: UUID): IO[Response[IO]] =
    agentAdmin(req)(s =>
      body[UpdateAgentReq](req)(r =>
        r.name.traverse(AgentAccounts.validName) match {
          case Left(m) => err(ErrorCode.InvalidInput, m)
          case Right(name) => users.updateAgent(id, name, r.disabled).flatMap {
              case true => activity.auditBy(s, "agent.update", id, UpdateAgentReq(name, r.disabled).asJson) *>
                  NoContent()
              case false => err(ErrorCode.AgentAccountNotFound)
            }
        }
      )
    )

  private def postAdminAgentKeys(req: Request[IO], id: UUID): IO[Response[IO]] =
    agentAdmin(req)(s =>
      withAgent(id)(body[CreateApiKeyReq](req)(r =>
        sessions.sessionFor(id).flatMap {
          case None => err(ErrorCode.AgentKeyForDisabled)
          case Some(agent) =>
            issueKey(agent, r, Some(err(ErrorCode.AgentKeyAdminScope)))(info =>
              activity.auditBy(
                s,
                "agent.key.create",
                id,
                Json.obj("key" -> info.id.asJson, "name" -> info.name.asJson, "scopes" -> info.scopes.asJson)
              )
            )
        }
      ))
    )

  private def deleteAdminAgentKey(req: Request[IO], id: UUID, kid: UUID): IO[Response[IO]] =
    agentAdmin(req)(s =>
      withAgent(id)(users.revokeKey(id, kid).flatMap {
        case true => activity.auditBy(s, "agent.key.revoke", id, Json.obj("key" -> kid.asJson)) *> NoContent()
        case false => err(ErrorCode.ApiKeyNotFound)
      })
    )

  private def getAdminAudit(req: Request[IO]): IO[Response[IO]] =
    admin(req)(_ =>
      activity.auditLog(
        param(req, "before").flatMap(_.toLongOption),
        param(req, "action"),
        intParam(req, "limit", 100, 500)
      ).flatMap(Ok(_))
    )
}

object UserRoutes {

  /** 保存した画像（アイコン・カスタム絵文字）の応答（nosniff・1 日のキャッシュ. CSP は付けない）。 */
  def imageResponse(contentType: String, bytes: fs2.Stream[IO, Byte], size: Long): Response[IO] =
    sbirds.http.HttpParts.imageStream(contentType, bytes, size)
}
