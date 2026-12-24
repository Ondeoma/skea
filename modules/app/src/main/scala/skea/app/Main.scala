package skea.app

import sbirds.db.*
import sbirds.links.IntegrationTokenStore

import skea.core.ErrorCode

import sbirds.observe.Log

import cats.effect.*
import cats.syntax.all.*
import com.comcast.ip4s.*
import doobie.implicits.*
import org.http4s.*
import org.http4s.ember.client.EmberClientBuilder
import org.http4s.ember.server.EmberServerBuilder
import sbirds.http.ServerTls.buildWithTls
import skea.api.*
import sbirds.auth.{IdpDirectory, OidcClient, OidcConfig}
import skea.auth.SecretBox
import skea.db.*
import skea.integrations.ScmApi
import sbirds.mail.{SmtpConfig, SmtpMailer}
import sbirds.observe.{HttpClientTelemetry, HttpTelemetry, Metrics, RumRoutes, Telemetry}
import sbirds.http.{
  BodyLimit, Errors, Health, RateLimit, RateLimitConfig, SecurityHeaders, Spa, UserEventRoutes, UserReconciler
}
import sbirds.shared.AppError
import sbirds.storage.{S3BlobStore, S3Config}

import scala.concurrent.duration.*

final case class AppConfig(port: Int,
                           bindHost: com.comcast.ip4s.Host,
                           db: DbConfig,
                           oidc: Option[OidcConfig],
                           api: ApiConfig,
                           staticDir: Option[String],
                           s3: Option[S3Config],
                           smtp: Option[SmtpConfig],
                           appSecret: String,
                           nodeId: String)

object Main extends IOApp.Simple {

  // ログにトレースの ID・操作したユーザーを載せるため、IOLocal の文脈を Java のライブラリから見えるようにする
  // （IORuntime を作る前に設定する必要がある. オブジェクトの初期化は main より先に動く）
  Telemetry.prepare()

  private val version =
    Option(getClass.getPackage.getImplementationVersion).orElse(sys.env.get("APP_VERSION")).getOrElse("dev")

  private given org.typelevel.log4cats.LoggerFactory[IO] = org.typelevel.log4cats.slf4j.Slf4jFactory.create[IO]

  def run: IO[Unit] =
    for {
      loaded <- Config.load
      // 画面に知らせる版と、使える機能（添付の保存先・メールの送信）
      cfg = loaded.copy(api =
        loaded.api.copy(version = version, attachments = loaded.s3.isDefined, mail = loaded.smtp.isDefined)
      )
      // IP ごとの回数の制限（RATE_LIMIT_AUTH・RATE_LIMIT_PUBLIC・TRUSTED_PROXIES）
      rate <- IO.fromEither(RateLimitConfig.fromEnv().left.map(new IllegalArgumentException(_)))
      n <- Database.migrateWithRetry(cfg.db, notReady = ErrorCode.DatabaseNotReady)
      _ <- sbirds.observe.Log.println(s"[skea] database migrated ($n migration(s) applied); node ${cfg.nodeId}")
      _ <- (for {
        _ <- Telemetry.resource("skea", version, runtime)
        xa <- Database.transactor(cfg.db)
        _ <- gauges(xa)
        // 外への呼び出しもトレースに出す（traceparent を付けて送る）
        http <- EmberClientBuilder.default[IO].withTimeout(30.seconds).build.map(HttpClientTelemetry(_))
        // 利用者が設定した URL（Webhook・自動化の Web リクエスト・リポジトリの API）へ送るクライアント. 確かめた IP にそのままつなぐ
        outHttp <- NetGuard.client.map(HttpClientTelemetry(_))
        users = new UserStore(xa)
        projects = new ProjectStore(xa)
        tasks = new TaskStore(xa)
        activity = new ActivityStore(xa)
        lock = new JobLock(xa, cfg.nodeId)
        box = SecretBox(cfg.appSecret, sbirds.auth.SecretBox.previous(sys.env.get("APP_SECRET_PREVIOUS")))
        integ = new IntegrationStore(xa, box)
        search = new SearchStore(xa, tasks)
        oidc <- Resource.eval(cfg.oidc.traverse(OidcClient.create(_, http)))
        blobs <- blobStore(cfg)
        // MCP の OAuth（sruru が resource を指定されて出した JWT）. リソースの URL は sruru のアプリの「MCP のリソースの URL」と同じ値
        mcpResource = cfg.api.publicUrl.stripSuffix("/") + "/mcp"
        sess = new SessionAuth(users, cfg.api, oidc.map(new sbirds.auth.McpAccessTokens(_, mcpResource)))
        access = new ProjectAccess(projects, tasks)
        hub = new EventHub(tasks, projects, integ)
        tokens = new IntegrationTokenStore(xa)
        pushStore = new sbirds.push.PushStore(xa, Some(box))
        push <- Resource.eval(sbirds.push.PushService.create(pushStore, http, cfg.api.publicUrl, "skea"))
        help = new HelpStore(xa)
        notifier = new NotifyService(
          activity,
          projects,
          users,
          help,
          sess,
          cfg.api,
          Some(new ChatNotifier(tokens, users, http, box, cfg.api)),
          Some(push)
        )
        files = new Attachments(tasks, users, hub, blobs)
        pending = new PendingUploads(help, files)
        svc = new TaskService(tasks, projects, access, hub, notifier, files, pending)
        stuiCh = new StuiChannels(tokens, http, box, cfg.api)
        hooks = new WebhookService(integ, outHttp, cfg.api, stuiCh)
        engine = new AutomationEngine(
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
          outHttp,
          lock,
          cfg.api
        )
        scmStore = new ScmStore(xa)
        scm = new ScmService(
          integ,
          tasks,
          scmStore,
          new ScmTargets(integ, tasks, projects, scmStore),
          hub,
          new ScmApi(outHttp),
          lock
        )
        mailer = cfg.smtp.map(new SmtpMailer(_))
        tplStore = new TemplateStore(xa)
        emojis = new EmojiStore(xa, cfg.api.customEmojiMax)
        reactions = new CommentReactions(tasks, emojis)
        tplSvc = new TemplateService(tplStore, projects, svc, sess, lock, cfg.api)
        imports = new ImportService(
          projects,
          users,
          tasks,
          svc,
          files,
          new JiraFetch(outHttp, cfg.api.maxUploadBytes),
          help,
          cfg.api
        )
        feedHub <- Resource.eval(sbirds.http.FeedHub[skea.api.FeedItem]())
        feed = new EventFeed(tasks, feedHub)
        cache <- Resource.eval(LinkServiceRoutes.newCache)
        _ <- Resource.eval(startupNotes(cfg))
        // IdP（sruru）で使えなくなった利用者を止める（知らせの受け口と、1 日 1 回の照らし合わせ. OIDC を使うときだけ）
        idpEvents = new IdpUserEvents(users)
        directory = new IdpDirectory(http, cfg.oidc)
        // アイコンの sruru との連携（sruru のアプリの設定を 1 分ごとに読む. 切り替わったら登録したアイコンの表示の URL を書き換える）
        avatarSync = new sbirds.http.AvatarSync(directory)
        loops = List[IO[Unit]](
          notifier.mailLoop(mailer),
          hooks.loop,
          hooks.purgeLoop,
          engine.loop,
          engine.scheduledLoop,
          engine.purgeLoop,
          scm.pollLoop,
          tplSvc.loop,
          feed.loop,
          dueLoop(tasks, activity, notifier, lock, cfg),
          Secrets.migrate(xa, lock, box),
          purgeLoop(users, activity, help, files, lock),
          // 保存した連携のトークンが、連携を始めた利用者のものかを確かめる（別のアカウントで許可されたものを消す）
          sbirds.links.LinkAccountCheck.run(
            cfg.api.linkServices.map(c => new sbirds.links.LinkClient(c.config, http, tokens, box)),
            tokens.subOf(_),
            Some(lock)
          ),
          avatarSync.poll()(on => users.applyAvatarSync(on).void)
        ) :+ UserReconciler.optional(oidc, http, lock, idpEvents)(users.oidcSubs)
        _ <- loops.traverse_(_.background)
        rest =
          // ロードバランサー用のヘルスチェック。DB（プライマリ）に書けない状態なら 503
          Health.routes(
            Database.isPrimary(xa),
            s"ok ${cfg.nodeId}",
            e => Log.report(ErrorCode.HealthCheckFailed, "", e)
          ) <+>
            UserEventRoutes.optional(oidc, idpEvents) <+>
            new AuthRoutes(oidc, users, activity, sess, access, cfg.api).routes <+>
            new UserRoutes(
              users,
              projects,
              activity,
              blobs,
              emojis,
              directory,
              sess,
              access,
              avatarSync
            ).routes <+>
            new ProjectMemberRoutes(projects, users, activity, sess, access).routes <+>
            new ProjectRoutes(
              projects,
              tasks,
              users,
              activity,
              svc,
              hub,
              files,
              pending,
              sess,
              access,
              cfg.api
            ).routes <+>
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
              cfg.api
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
              cfg.api
            ).routes <+>
            new SearchRoutes(search, projects, activity, sess, access).routes <+>
            new RecentEmojiRoutes(new sbirds.db.RecentEmojiStore(xa), sess, access).routes <+>
            new CrossBoardRoutes(new CrossBoardStore(xa, tasks, help), projects, svc, sess, access).routes <+>
            new IntegrationRoutes(
              integ,
              projects,
              users,
              activity,
              hooks,
              stuiCh,
              engine,
              sess,
              access,
              cfg.api
            ).routes <+>
            new ScmRoutes(integ, scmStore, projects, activity, scm, sess, access, cfg.api).routes <+>
            new TemplateRoutes(tplStore, tplSvc, imports, activity, sess, access).routes <+>
            new StreamRoutes(feed, sess, access).routes <+>
            new OAuthRoutes(new OAuthStore(xa), activity, sess, access, cfg.api).routes <+>
            new LinkServiceRoutes(tokens, http, box, cache, sess, access, cfg.api).routes <+>
            RumRoutes.routes <+>
            new PushRoutes(pushStore, push, sess, access).routes
        uploadKeys = sbirds.mcp.McpUploads.Keys.of(box.encrypt, box.decrypt)
        mcpOAuth = cfg.oidc.map(o =>
          sbirds.mcp.McpServer.OAuthResource(mcpResource, o.issuer, List("skea:read", "skea:write"))
        )
        app = rest <+> new McpRoutes(rest, sess, cfg.api.publicUrl, uploadKeys, cfg.api.maxUploadBytes, mcpOAuth).routes
        // ビルド済みの画面の配信。存在しないパスは index.html（SPA）
        web <- Resource.eval(cfg.staticDir.traverse(spa(_, sess, cfg.oidc.map(_.issuer))))
        all = web.fold(app)(app <+> _)
        httpApp <- HttpTelemetry(
          Errors.handle(secured(rateLimited(all, rate), cfg.api.maxUploadBytes).orNotFound, ErrorCode.Unexpected),
          apiPaths.map("/" + _)
        )
        _ <- EmberServerBuilder.default[IO]
          .withHost(cfg.bindHost)
          .withPort(Port.fromInt(cfg.port).getOrElse(port"8080"))
          .withShutdownTimeout(5.seconds)
          .withHttpApp(httpApp)
          .buildWithTls
        _ <- Resource.eval(sbirds.observe.Log.println(s"[skea] listening on :${cfg.port} (${cfg.api.publicUrl})"))
      } yield ()).useForever
    } yield ()

  /** DB から定期的に読むメトリクス（skorimako のダッシュボード・アラート用）。 */
  private def gauges(xa: doobie.Transactor[IO]): Resource[IO, Unit] = {
    def q(sqlText: doobie.Fragment): IO[Long] = sqlText.query[Long].unique.transact(xa)
    // 未完了のタスク（削除・アーカイブしたプロジェクトのものは除く）
    val open = fr"""from task t join status s on s.id = t.status_id join project p on p.id = t.project_id
                    where t.deleted_at is null and not p.archived and s.category <> 'done'"""
    List(
      Metrics.gauge("skea.users.total", "有効なユーザーの数")(q(sql"select count(*) from app_user where not disabled")),
      Metrics.gauge(
        "skea.users.active_24h",
        "24時間以内にログインしたユーザーの数"
      )(q(sql"select count(*) from app_user where last_login_at > now() - interval '24 hours'")),
      Metrics.gauge(
        "skea.sessions.active",
        "有効なセッションの数"
      )(q(sql"select count(*) from session where expires_at > now()")),
      Metrics.gauge("skea.tasks.open", "未完了のタスクの数")(q(fr"select count(*)" ++ open)),
      Metrics.gauge("skea.tasks.overdue", "期日を過ぎた未完了のタスクの数")(q(fr"select count(*)" ++ open ++
        fr"and t.due_date < current_date")),
      Metrics.gauge("skea.sprints.active", "進行中のスプリントの数")(q(
        sql"select count(*) from sprint s join project p on p.id = s.project_id where s.state = 'active' and not p.archived"
      )),
      Metrics.gauge(
        "skea.mail.outbox",
        "送信待ちのメールの数"
      )(q(sql"select count(*) from mail_outbox where sent_at is null and not skipped")),
      Metrics.gauge(
        "skea.webhook.pending",
        "送信待ちの Webhook の数"
      )(q(sql"select count(*) from webhook_delivery where done_at is null and not failed"))
    ).sequence_
  }

  /** ウイルスチェックの設定（CLAMAV・CLAMAV_ON_FAIL・CLAMAV_MAX_MB. CLAMAV がなければ調べない）。 */
  private val scanConfig: IO[Option[sbirds.storage.ScanConfig]] =
    IO.fromEither(sbirds.storage.ScanConfig.fromEnv(sbirds.http.Env.opt).left.map(new IllegalArgumentException(_)))

  private def blobStore(cfg: AppConfig): Resource[IO, Option[sbirds.storage.BlobStore]] = cfg.s3 match {
    case Some(c) => S3BlobStore.resource(c).evalTap(_.ensureBucket).evalMap(b =>
        scanConfig.map(scan => Some(sbirds.storage.ScanningBlobStore.wrap(b, scan)))
      )
    case None => Resource.eval(sbirds.observe.Log.println("[skea] WARNING: S3_ENDPOINT が未設定のため、添付ファイルは使えません").as(None))
  }

  private def startupNotes(cfg: AppConfig): IO[Unit] =
    IO.whenA(cfg.smtp.isEmpty)(sbirds.observe.Log.println("[skea] WARNING: SMTP_HOST が未設定のため、メールは送りません")) *>
      IO.whenA(
        cfg.oidc.isEmpty
      )(sbirds.observe.Log.println("[skea] WARNING: OIDC が未設定です。開発用のログイン（DEV_LOGIN）を使います。本番では使わないでください"))

  /** 期日が近い・過ぎたタスクを担当者に1日1回通知する（1時間ごとに確認）。 */
  private def dueLoop(tasks: TaskStore,
                      activity: ActivityStore,
                      notifier: NotifyService,
                      lock: JobLock,
                      cfg: AppConfig): IO[Unit] =
    Periodic.run(2.minutes, 1.hour, ErrorCode.DueCheckFailed)(lock.exclusive("due-check", 50.minutes) {
      val zone = Op.zone(cfg.api.timezone)
      val today = java.time.LocalDate.now(zone)
      val since = today.atStartOfDay(zone).toInstant
      tasks.dueSoon(today).flatMap(_.traverse_ {
        (tid, pid, key, title, due, assignee) =>
          activity.dueNotified(assignee, tid, since).ifM(
            IO.unit, {
              val when = if due.isBefore(today) then "期日を過ぎています" else if due == today then "今日が期日です" else "明日が期日です"
              notifier.send(
                skea.shared.NotificationKind.Due,
                Set(assignee),
                None,
                pid,
                Some(tid),
                None,
                s"$key: $when",
                title,
                s"/tasks/$key"
              )
            }
          )
      })
    })

  /** 期限切れのセッション・古い通知、使われなかった窓口の一時置き場（1 日より前のもの. S3 のファイルも）を消す。 */
  private def purgeLoop(users: UserStore,
                        activity: ActivityStore,
                        help: HelpStore,
                        files: Attachments,
                        lock: JobLock): IO[Unit] =
    Periodic.run(10.minutes, 1.hour, ErrorCode.PurgeFailed)(lock.exclusive("purge", 50.minutes)(
      IO.realTimeInstant.flatMap(now =>
        users.purgeExpired(now) *> activity.purgeOld(180).void *>
          help.purgePending(None, now.minusSeconds(86400)).flatMap(files.remove)
      )
    ))

  /**
   * すべての応答に付けるセキュリティ用のヘッダー（個別に付けたものは上書きしない）と、リクエスト本文の大きさの上限
   * （ファイルのアップロード（multipart と MCP の受け口）は MAX_UPLOAD_MB（と multipart の見出しの分の余裕 1MB）、MCP は base64 のファイルの分（約 14MB）、自動化の受信 Webhook は 64KB、
   * リポジトリの受信 Webhook は 10MB、それ以外は 2MB）。
   */
  private def secured(routes: HttpRoutes[IO], maxUpload: Long): HttpRoutes[IO] = {
    val headers = SecurityHeaders.Policy(
      referrer = Some("same-origin"),
      csp = Some("frame-ancestors 'none'; object-src 'none'; base-uri 'self'")
    )
    def limitOf(req: Request[IO]): Long =
      if req.contentType.exists(_.mediaType.isMultipart) || req.pathInfo.renderString == "/mcp/uploads" then
        maxUpload + 1024 * 1024
      else if req.pathInfo.renderString == "/mcp" then sbirds.mcp.McpCaller.MaxBodyBytesWithFiles
      else if req.pathInfo.renderString.startsWith("/hooks/automation/") then 64L * 1024
      else if req.pathInfo.renderString.startsWith("/hooks/") then 10L * 1024 * 1024
      else 2L * 1024 * 1024
    def tooLarge(limit: Long): AppError =
      if limit >= maxUpload then
        AppError(ErrorCode.UploadTooLarge, s"ファイルが大きすぎます（上限 ${maxUpload / 1024 / 1024}MB）")
      else AppError(ErrorCode.RequestTooLarge)
    SecurityHeaders(headers)(BodyLimit(req => Some(limitOf(req)), (_, limit) => tooLarge(limit))(routes))
  }

  /**
   * IP ごとの回数の制限（1分あたり・ノードごと。0 なら制限しない）。数え方は全サービス共通（sbirds.http.RateLimit.standard）:
   * ログイン（/auth/…）と OAuth の認可の画面（/oauth/authorize）を RATE_LIMIT_AUTH（既定 20）、
   * OAuth のトークンの発行・失効（/oauth/token・/oauth/revoke）と公開の API（/api/public/…）を RATE_LIMIT_PUBLIC（既定 120）で数える。
   * skea では、ログインなしで届くヘルプデスクの窓口の案内（/api/help/portal/…）と自動化の受信 Webhook（/hooks/automation/…）も
   * RATE_LIMIT_PUBLIC で数える。
   */
  private def rateLimited(routes: HttpRoutes[IO], cfg: RateLimitConfig): HttpRoutes[IO] =
    RateLimit.standard(routes, cfg, ErrorCode.TooManyRequests)(b => {
      case RateLimit.Path("api" :: "help" :: "portal" :: _) | RateLimit.Path("hooks" :: "automation" :: _) => b.public
    })

  /**
   * 画面の CSP。スクリプトは自分のサイトのものと、index.html に直接書いたもの（テーマの読み込み. ハッシュで許す）、
   * skorimako のブラウザの観測（RUM）が設定されていればその読み込みと送信だけ。画像はアイコン（IdP の画像は外部の https）のため広めにする
   * （説明・コメントの外部の画像は、サーバーで HTML にするときにリンクにしている）。
   */
  def spaCsp(indexHtml: String, issuer: Option[String], rum: Option[String] = RumRoutes.origin): String =
    Spa.pageCsp(indexHtml, rum, Spa.httpOrigin(issuer))

  /** ビルド済みの画面の配信（画面の CSP を付ける）。存在しないパスは index.html（SPA）。 */
  private def spa(dir: String, sess: SessionAuth, issuer: Option[String]): IO[HttpRoutes[IO]] =
    Spa.indexHtml(dir).map { indexHtml =>
      val csp = spaCsp(indexHtml, issuer)
      Spa.routes(
        dir,
        Spa.startsWith(apiPaths*),
        finish = (_, r) => r.putHeaders("Content-Security-Policy" -> csp),
        appNames = sess.appNames
      )
    }

  /** バックエンドのパスの先頭（画面の index.html を返さない. トレース・アクセスログの対象）。 */
  private val apiPaths = List("api", "auth", "hooks", "mcp", "oauth")
}
