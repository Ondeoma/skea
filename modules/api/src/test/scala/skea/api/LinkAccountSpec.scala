package skea.api

import cats.effect.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.client.Client
import org.http4s.dsl.io.*
import org.http4s.headers.{Cookie, Location}
import org.http4s.implicits.*
import sbirds.links.{IntegrationTokenStore, LinkAccountCheck, LinkClient}
import skea.auth.SecretBox
import skea.db.*

import java.util.UUID

/**
 * stui との連携（連携する側）で、利用者を取り違えない: skea の A が連携を始めたのに、stui で B が許可したトークンは保存しない.
 * 保存済みの混ざったトークンは片付けで消す. stui は偽物（トークンの応答の sub と /oauth/whoami の答えを決められる）. DB を使う（ApiDbSuite）.
 */
class LinkAccountSpec extends ApiDbSuite {

  private val box = SecretBox(ApiDbSuite.TestSecret)
  private val stuiCfg =
    LinkService("stui", "https://chat.test", "skea", "skea-secret-0123456789", Some("http://stui.internal"))
  override protected def apiCfg: ApiConfig = super.apiCfg.copy(linkServices = List(stuiCfg))

  /** 偽の stui: トークンの持ち主は tokenSub、whoami は owners（トークン → sub）で答える. 失効させたトークンを覚える. */
  private final class FakeStui(tokenSub: String, owners: Map[String, String], revoked: Ref[IO, List[String]]) {
    val client: Client[IO] = Client.fromHttpApp(HttpRoutes.of[IO] {
      case POST -> Root / "oauth" / "token" =>
        Ok(Json.obj("access_token" -> "tok-new".asJson, "token_type" -> "Bearer".asJson, "sub" -> tokenSub.asJson))
      case req @ POST -> Root / "oauth" / "revoke" =>
        req.as[UrlForm].flatMap(f => revoked.update(_ ++ f.getFirst("token"))) *> Ok()
      case req @ POST -> Root / "oauth" / "whoami" =>
        req.as[UrlForm].flatMap(f =>
          Ok(f.getFirst("token").flatMap(owners.get).fold(Json.obj("active" -> false.asJson))(s =>
            Json.obj("active" -> true.asJson, "sub" -> s.asJson)
          ))
        )
    }.orNotFound)
  }

  private def location(r: Response[IO]): Uri = r.headers.get[Location].map(_.uri).getOrElse(uri"")

  /** 連携を始めて（login_hint を確かめ）、stui から戻ったときの戻り先. */
  private def connect(stui: FakeStui, tokens: IntegrationTokenStore, sub: String): IO[(Uri, Uri, UUID)] = {
    val xa = xaFixture()
    val users = new UserStore(xa)
    val sess = new SessionAuth(users, apiCfg)
    val projects = new ProjectStore(xa)
    val tasks = new TaskStore(xa)
    for {
      cache <- LinkServiceRoutes.newCache
      routes = new LinkServiceRoutes(tokens, stui.client, box, cache, sess, new ProjectAccess(projects, tasks), apiCfg)
        .routes.orNotFound
      u <- users.upsert(sub, "連携 太郎", None, None)
      ck <- sess.issue(u)
      cookie = Cookie(RequestCookie(ck.name, ck.content))
      go <- routes.run(Request[IO](Method.GET, uri"/api/integrations/stui/connect").putHeaders(cookie))
      state = location(go).query.params("state")
      back <- routes.run(Request[IO](
        Method.GET,
        uri"/api/integrations/stui/callback".withQueryParams(Map("state" -> state, "code" -> "c1"))
      ).putHeaders(cookie))
    } yield (location(go), location(back), u.id)
  }

  test("stui で別の人が許可したトークンは失効させて保存せず、account_mismatch で戻す. 同じ人なら保存する") {
    if dbCfg.isEmpty then IO(assume(false, "TEST_DATABASE_URL が未設定"))
    else {
      val tokens = new IntegrationTokenStore(xaFixture())
      val sub = s"sub-${UUID.randomUUID()}"
      for {
        revoked <- Ref.of[IO, List[String]](Nil)
        other <- connect(new FakeStui("someone-else", Map.empty, revoked), tokens, sub)
        (go, back, uid) = other
        none <- tokens.token(uid, "stui")
        rs <- revoked.get
        same <- connect(new FakeStui(sub, Map.empty, revoked), tokens, sub)
        saved <- tokens.token(same._3, "stui")
      } yield {
        assertEquals(go.query.params.get("login_hint"), Some(sub))
        assertEquals(back.query.params.get("result"), Some("account_mismatch"))
        assertEquals(none, None)
        assertEquals(rs, List("tok-new"))
        assertEquals(same._2.query.params.get("result"), Some("connected"))
        assert(saved.isDefined)
      }
    }
  }

  test("片付け: 保存済みのトークンのうち、stui では別の人のものを失効させて消す") {
    if dbCfg.isEmpty then IO(assume(false, "TEST_DATABASE_URL が未設定"))
    else {
      val xa = xaFixture()
      val tokens = new IntegrationTokenStore(xa)
      val users = new UserStore(xa)
      val (subA, subB) = (s"sub-a-${UUID.randomUUID()}", s"sub-b-${UUID.randomUUID()}")
      def put(uid: UUID, t: String) =
        tokens.saveToken(uid, "stui", box.encrypt(t, LinkClient.tokenContext(uid, "stui")))
      for {
        revoked <- Ref.of[IO, List[String]](Nil)
        a <- users.upsert(subA, "A", None, None)
        b <- users.upsert(subB, "B", None, None)
        _ <- put(a.id, "tok-of-b") *> put(b.id, "tok-of-b2")
        stui = new FakeStui("", Map("tok-of-b" -> subB, "tok-of-b2" -> subB), revoked)
        link = new LinkClient(stuiCfg.config, stui.client, tokens, box)
        n <- LinkAccountCheck.once(List(link), tokens.subOf(_))
        ta <- link.token(a.id)
        tb <- link.token(b.id)
        rs <- revoked.get
      } yield {
        assert(n >= 1, n.toString)
        assertEquals(ta, None)
        assertEquals(tb, Some("tok-of-b2"))
        assert(rs.contains("tok-of-b"), rs.toString)
      }
    }
  }
}
