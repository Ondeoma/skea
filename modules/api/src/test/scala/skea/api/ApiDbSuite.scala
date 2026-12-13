package skea.api

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.client.Client
import org.http4s.headers.Authorization
import org.http4s.implicits.*
import skea.core.*
import skea.db.*

import java.util.UUID

/**
 * DB を使う API のテストの共通部分（DB の用意・本番と同じ組み立てのルート・リクエストの送り方）。
 * TEST_DATABASE_URL がなければ飛ばす（例: jdbc:postgresql://localhost:54339/skea_test）。
 */
abstract class ApiDbSuite extends CatsEffectSuite {

  protected val cfg: Option[DbConfig] = sys.env.get("TEST_DATABASE_URL").map(url =>
    DbConfig(url, sys.env.getOrElse("TEST_DATABASE_USER", "skea"), sys.env.getOrElse("TEST_DATABASE_PASSWORD", "skea"))
  )

  protected val xaFixture = ResourceSuiteLocalFixture(
    "xa",
    cfg.fold(Resource.eval(IO.raiseError[doobie.Transactor[IO]](new RuntimeException("no db"))))(c =>
      Resource.eval(Database.migrate(c)) *> Database.transactor(c)
    )
  )

  override def munitFixtures = if cfg.isDefined then List(xaFixture) else Nil

  protected val publicUrl = "http://localhost:8090"

  /** 取り込みで添付ファイルを取りに行く先（Jira の代わり）。 */
  protected def jiraApp: HttpApp[IO] = HttpApp.notFound[IO]
  protected def apiCfg: ApiConfig = ApiConfig(adminGroups = Set.empty, cookieSecure = false, publicUrl = publicUrl)

  /** 本番と同じ組み立てのルート（外部への送信はしない）。 */
  protected final class Env(xa: doobie.Transactor[IO]) {
    val users = new UserStore(xa)
    val projects = new ProjectStore(xa)
    val tasks = new TaskStore(xa)
    val search = new SearchStore(xa, tasks)
    val activity = new ActivityStore(xa)
    val box = skea.auth.SecretBox(ApiDbSuite.TestSecret)
    val integ = new IntegrationStore(xa, box)
    val help = new HelpStore(xa)
    val sess = new SessionAuth(users, apiCfg)
    val access = new ProjectAccess(projects, tasks)
    val hub = new EventHub(tasks, projects, integ)
    val notifier = new NotifyService(activity, projects, users, help, sess, apiCfg)
    val blobs = new sbirds.storage.MemoryBlobStore
    val files = new Attachments(tasks, users, hub, Some(blobs))
    val svc = new TaskService(tasks, projects, access, hub, notifier, files, Set.empty)
    val emoji = new EmojiStore(xa)
    val jira = Client.fromHttpApp(jiraApp)
    val engine = new AutomationEngine(
      integ,
      tasks,
      projects,
      users,
      activity,
      search,
      sess,
      access,
      svc,
      notifier,
      Client.fromHttpApp(HttpApp.notFound[IO]),
      new JobLock(xa, "test"),
      apiCfg
    )
    // 自動化・Webhook・リポジトリ連携（外部への送信はしない）
    private val noHttp = Client.fromHttpApp(HttpApp.notFound[IO])
    private val stuiCh = new StuiChannels(new sbirds.links.IntegrationTokenStore(xa), noHttp, box, apiCfg)
    private val integration = new IntegrationRoutes(
      integ,
      projects,
      users,
      activity,
      new WebhookService(integ, noHttp, apiCfg, stuiCh),
      stuiCh,
      engine,
      new ScmService(
        integ,
        tasks,
        projects,
        hub,
        new skea.integrations.ScmApi(noHttp),
        new JobLock(xa, "test-scm")
      ),
      sess,
      access,
      apiCfg
    )
    val rest: HttpRoutes[IO] =
      new ProjectRoutes(projects, tasks, users, activity, svc, hub, files, sess, access, apiCfg).routes <+>
        integration.routes <+>
        new TaskRoutes(
          tasks,
          users,
          activity,
          integ,
          svc,
          hub,
          engine,
          files,
          emoji,
          sess,
          access,
          apiCfg
        ).routes <+>
        new HelpRoutes(help, projects, tasks, activity, svc, hub, notifier, files, sess, access, apiCfg).routes <+>
        new SearchRoutes(search, projects, activity, sess, access).routes <+>
        new UserRoutes(
          users,
          projects,
          activity,
          Some(blobs),
          emoji,
          sbirds.auth.IdpDirectory.none,
          sess,
          access
        ).routes <+>
        new TemplateRoutes(
          new TemplateStore(xa),
          new TemplateService(new TemplateStore(xa), projects, svc, sess, new JobLock(xa, "test"), apiCfg),
          new ImportService(
            projects,
            users,
            tasks,
            svc,
            files,
            new JiraFetch(jira, apiCfg.maxUploadBytes),
            apiCfg
          ),
          activity,
          sess,
          access
        ).routes
    val app: HttpApp[IO] = (rest <+> new McpRoutes(rest, sess, publicUrl).routes).orNotFound

    def user(name: String, email: Option[String] = None): IO[(User, String)] =
      users.upsert(
        s"test:${UUID.randomUUID()}",
        name,
        Some(email.getOrElse(s"${UUID.randomUUID().toString.take(8)}@example.com")),
        None
      )
        .flatMap(u => sess.issue(u).map(c => (u, c.content)))

    /** 送って、状態と JSON の本文を返す。 */
    def send(req: Request[IO]): IO[(Status, Json)] =
      app.run(req).flatMap(r =>
        r.bodyText.compile.string.map(b => (r.status, io.circe.parser.parse(b).getOrElse(Json.Null)))
      )

    /** 画面（Cookie のセッション）から送る。 */
    def call(token: String, method: Method, path: String, body: Option[Json] = None): IO[(Status, Json)] = {
      val base = Request[IO](method, Uri.unsafeFromString(path)).addCookie("skea_session", token).putHeaders("Origin" ->
        publicUrl)
      send(body.fold(base)(base.withEntity(_)))
    }

    /** APIキー（Bearer）で送る。 */
    def callKey(key: String, method: Method, path: String, body: Option[Json] = None): IO[(Status, Json)] = {
      val base = Request[IO](
        method,
        Uri.unsafeFromString(path)
      ).putHeaders(Authorization(Credentials.Token(AuthScheme.Bearer, key)))
      send(body.fold(base)(base.withEntity(_)))
    }

    def get(token: String, path: String) = call(token, Method.GET, path)

    /** ファイルを multipart/form-data（file）で送る。 */
    def upload(token: String, path: String, name: String, ct: MediaType, bytes: Array[Byte]): IO[(Status, Json)] =
      org.http4s.multipart.Multiparts.forSync[IO].flatMap(_.multipart(Vector(
        org.http4s.multipart.Part.fileData[IO](
          "file",
          name,
          Entity.stream(fs2.Stream.emits(bytes.toSeq).covary[IO], Some(bytes.length.toLong)),
          org.http4s.headers.`Content-Type`(ct)
        )
      ))).flatMap { mp =>
        send(Request[IO](
          Method.POST,
          Uri.unsafeFromString(path)
        ).addCookie("skea_session", token).putHeaders("Origin" -> publicUrl)
          .withEntity(mp).putHeaders(mp.headers))
      }
    def post(token: String, path: String, body: Json) = call(token, Method.POST, path, Some(body))
    def put(token: String, path: String, body: Json) = call(token, Method.PUT, path, Some(body))
  }

  protected def withEnv(name: String)(body: Env => IO[Unit]): Unit =
    test(name) {
      if cfg.isEmpty then IO(assume(false, "TEST_DATABASE_URL が未設定")) else body(new Env(xaFixture()))
    }
}

object ApiDbSuite {

  /** テストの APP_SECRET（32 文字以上）. */
  val TestSecret = "test-secret-0123456789abcdefghijk"
}
