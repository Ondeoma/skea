package skea.api

import cats.effect.*
import cats.syntax.all.*
import org.http4s.*
import sbirds.auth.{McpAccessTokens, McpGrant}
import sbirds.http.{SessionAuthBase, SessionCookie}
import skea.auth.ApiKeys
import skea.core.*
import skea.db.*

import java.time.Instant
import java.util.UUID

/**
 * 認証: Cookie のセッション、`Authorization: Bearer <APIキー>`、または sruru が MCP 用に出したアクセストークン（JWT）。
 * mcpTokens を渡すと、Claude Code などが OAuth で受け取ったトークンで MCP（とツールが呼ぶ REST）を使える。
 */
final class SessionAuth(users: UserStore, cfg: ApiConfig, mcp: Option[McpAccessTokens] = None)
  extends SessionAuthBase[AuthSession](
    new SessionCookie(cfg.cookieName, cfg.cookieSecure, cfg.sessionTtl),
    ApiKeys.looksLike
  ) {

  override protected def mcpTokens: Option[McpAccessTokens] = mcp

  /**
   * MCP のアクセストークンの持ち主: sub の利用者（一度 skea にログインした人. 無効・IdP で停止中・エージェント専用アカウントは除く）。
   * API キーと同じ扱い（MCP 経由・スコープは read〈:write があれば write も〉・プロジェクトの制限なし・管理の権限なし）。
   * キーの ID はクライアントごとに決まった値（クライアントの ID から作る）。
   */
  override protected def findOAuth(g: McpGrant, req: Request[IO]): IO[Option[AuthSession]] =
    users.usableIdBySub(g.sub).flatMap(_.flatTraverse(users.withGroups)).map(_.map { (u, gs) =>
      val scopes = Set(Scope.Read) ++ Option.when(g.canWrite)(Scope.Write)
      val kid = UUID.nameUUIDFromBytes(("oauth:" + g.clientId).getBytes(java.nio.charset.StandardCharsets.UTF_8))
      AuthSession(u, gs, isAdmin(u, gs), AuthVia.ApiKey(kid, scopes, None, mcp = true))
    })

  private def isAdmin(u: User, gs: List[Group]) = u.isAdmin || gs.exists(g => cfg.adminGroups.contains(g.name))

  protected def findKey(hash: Array[Byte], req: Request[IO], now: Instant): IO[Option[AuthSession]] =
    users.findKey(hash, now).map(_.map { (u, gs, kid, scopes, x) =>
      val mcp = SessionAuthBase.mcp(req, "X-Skea-Mcp")
      AuthSession(u, gs, isAdmin(u, gs), AuthVia.ApiKey(kid, scopes.flatMap(Scope.parse).toSet, x.map(_.toSet), mcp))
    })

  protected def findSession(hash: Array[Byte], now: Instant): IO[Option[AuthSession]] =
    users.findSession(hash, now).map(_.map((u, gs) => AuthSession(u, gs, isAdmin(u, gs))))

  protected def sessionClaims(hash: Array[Byte]): IO[Option[String]] = users.sessionClaims(hash)

  protected def deleteSession(hash: Array[Byte]): IO[Unit] = users.deleteSession(hash)

  /** 代理の操作の相手をメールで引く（無効な人は除く）。 */
  def userIdByEmail(addr: String): IO[Option[java.util.UUID]] = users.idByEmail(addr)

  /**
   * 代理の操作のための、ほかの利用者のセッション（無効な人は不可）。経路（APIキーとそのスコープ・プロジェクトの制限）は元のまま引き継ぎ、
   * システム管理者の権限は持たせない。
   */
  def onBehalfOf(s: AuthSession, userId: java.util.UUID): IO[Option[AuthSession]] =
    users.withGroups(userId).map(_.filterNot(_._1.disabled).map((u, gs) =>
      AuthSession(u, gs, isAdmin = false, via = s.via)
    ))

  def publicUrl: String = cfg.publicUrl
  def devLogin: Boolean = cfg.devLogin

  /** 別のユーザーとしての権限確認用（通知の宛先・自動化の実行ユーザー）。無効なユーザーは None。 */
  def sessionFor(userId: UUID, via: AuthVia = AuthVia.Session): IO[Option[AuthSession]] =
    users.withGroups(userId).map(_.map((u, gs) => AuthSession(u, gs, isAdmin(u, gs), via)))

  /** claims: LoginResult.sessionClaims（開発用のログインでは None）. */
  def issue(user: User, claims: Option[String] = None): IO[ResponseCookie] =
    cookie.issue((hash, expires) => users.createSession(hash, user.id, expires, claims))

  /** セッションを消す. Cookie を消す指示を返す. */
}
