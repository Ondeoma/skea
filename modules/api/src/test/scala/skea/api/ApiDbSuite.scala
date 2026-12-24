package skea.api

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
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
abstract class ApiDbSuite extends DbSuite {

  protected val publicUrl = "http://localhost:8090"

  /** 取り込みで添付ファイルを取りに行く先（Jira の代わり）。 */
  protected def jiraApp: HttpApp[IO] = HttpApp.notFound[IO]

  /** リポジトリのサービスの API（過去の分の取り込み・ポーリング）の代わり. */
  protected def scmApp: HttpApp[IO] = HttpApp.notFound[IO]
  protected def apiCfg: ApiConfig = ApiConfig(adminGroups = Set.empty, cookieSecure = false, publicUrl = publicUrl)

  /** 本番と同じ組み立てのルート（外部への送信はしない）。 */
  protected final class Env(val xa: doobie.Transactor[IO]) {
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
    val pending = new PendingUploads(help, files)
    val svc = new TaskService(tasks, projects, access, hub, notifier, files, pending)
    val emoji = new EmojiStore(xa)
    val reactions = new CommentReactions(tasks, emoji)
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
    val scmStore = new ScmStore(xa)
    val scm = new ScmService(
      integ,
      tasks,
      scmStore,
      new ScmTargets(integ, tasks, projects, scmStore),
      hub,
      new skea.integrations.ScmApi(Client.fromHttpApp(scmApp)),
      new JobLock(xa, "test-scm")
    )
    // 自動化・Webhook（外部への送信はしない）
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
      sess,
      access,
      apiCfg
    )
    val rest: HttpRoutes[IO] =
      new ProjectMemberRoutes(projects, users, activity, sess, access).routes <+>
        new ProjectRoutes(projects, tasks, users, activity, svc, hub, files, pending, sess, access, apiCfg).routes <+>
        integration.routes <+>
        new ScmRoutes(integ, scmStore, projects, activity, scm, sess, access, apiCfg).routes <+>
        new TaskRoutes(
          tasks,
          users,
          activity,
          integ,
          svc,
          hub,
          engine,
          files,
          reactions,
          sess,
          access,
          apiCfg
        ).routes <+>
        new HelpRoutes(
          help,
          projects,
          tasks,
          activity,
          svc,
          hub,
          notifier,
          files,
          pending,
          reactions,
          sess,
          access,
          apiCfg
        ).routes <+>
        new SearchRoutes(search, projects, activity, sess, access).routes <+>
        new RecentEmojiRoutes(new sbirds.db.RecentEmojiStore(xa), sess, access).routes <+>
        new CrossBoardRoutes(new CrossBoardStore(xa, tasks, help), projects, svc, sess, access).routes <+>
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
            help,
            apiCfg
          ),
          activity,
          sess,
          access
        ).routes
    val app: HttpApp[IO] =
      (rest <+> new McpRoutes(
        rest,
        sess,
        publicUrl,
        sbirds.mcp.McpUploads.Keys.of(box.encrypt, box.decrypt),
        apiCfg.maxUploadBytes
      ).routes).orNotFound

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
    def delete(token: String, path: String) = call(token, Method.DELETE, path, None)
  }

  protected def withEnv(name: String)(body: Env => IO[Unit]): Unit = withDb(name)(xa => body(new Env(xa)))
}

object ApiDbSuite {

  /** テストの APP_SECRET（32 文字以上）. */
  val TestSecret = "test-secret-0123456789abcdefghijk"
}
