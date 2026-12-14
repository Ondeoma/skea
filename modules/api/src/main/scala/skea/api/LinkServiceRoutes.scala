package skea.api

import sbirds.links.{IntegrationTokenStore, LinkClient, LinkFailure, LinkRoutes, LinkSite, LinkTitles}

import skea.core.ErrorCode

import cats.effect.*
import cats.syntax.all.*
import io.circe.{Decoder, Json}
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.client.Client
import skea.auth.SecretBox
import skea.shared.*
import sbirds.shared.SafePath

import java.util.UUID

/**
 * 外部サービスとの OAuth の連携（docs/skiwi-integration.md・docs/skawau-integration.md・docs/stui-integration.md）。
 * 各ユーザーが OAuth 2.0（認可コード + PKCE）で相手のサービスを許可し、skea は本人の権限で、貼られたリンク先の名前
 * （skiwi のページのタイトル・skawau のファイル名）を読む。stui には通知を送る（ChatNotifier）。トークンは APP_SECRET の鍵で暗号化して保存する。
 * 連携の始まり・戻り・やめる（/api/integrations/{サービス}/connect・callback・connection）は sbirds.links の LinkRoutes。
 */
final class LinkServiceRoutes(store: IntegrationTokenStore,
                              http: Client[IO],
                              box: SecretBox,
                              titles: LinkServiceRoutes.Cache,
                              val sessions: SessionAuth,
                              val access: ProjectAccess,
                              cfg: ApiConfig)
  extends RouteSupport {
  import LinkServiceRoutes.*

  private val links: Map[String, LinkClient] =
    cfg.linkServices.map(c => c.provider -> new LinkClient(c.config, http, store, box)).toMap

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "integrations" / "links" => getIntegrationsLinks(req)
    case req @ POST -> Root / "api" / "integrations" / p / "titles" if kinds.contains(p) =>
      postIntegrationTitles(req, p)
  } <+> new LinkRoutes(site, kinds.contains).routes

  /** 連携の入口のうち skea で決めること（Cookie のセッションだけ・戻り先・名前のキャッシュを捨てる）。 */
  private object site extends LinkSite {

    // 連携を始めた利用者の IdP の sub（相手に login_hint で渡し、トークンの持ち主と照らす）
    def subOf(uid: UUID): IO[Option[String]] = store.subOf(uid)
    def publicUrl: String = cfg.publicUrl
    def link(p: String): Option[LinkClient] = links.get(p)
    def withUser(req: Request[IO])(f: UUID => IO[Response[IO]]): IO[Response[IO]] = sessionOnly(req)(s => f(s.user.id))
    def notConfigured(p: String): IO[Response[IO]] =
      err(ErrorCode.LinkServiceNotConfigured, s"$p との連携は設定されていません")

    // 同じサイトのパスだけ。開発中（DEV_LOGIN）は画面の開発サーバー（http://localhost:…）にも戻せる
    override def allowBack(to: String): Boolean =
      SafePath.isLocal(to) || cfg.devLogin && Uri.fromString(to).toOption.exists(u =>
        u.scheme.exists(_.value.toString == "http") &&
          u.authority.exists(a => a.userInfo.isEmpty && Set("localhost", "127.0.0.1").contains(a.host.value))
      )

    override def onConnected(uid: UUID, p: String): IO[Unit] = titles.forget(p, uid)
    override def onDisconnected(uid: UUID, p: String): IO[Unit] = titles.forget(p, uid)
  }

  /** 設定されたサービスと、自分が連携済みかどうか。 */
  private def getIntegrationsLinks(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s =>
      sessions.appNames(req).flatMap(names =>
        cfg.linkServices.traverse(c =>
          store.token(s.user.id, c.provider).map(t =>
            // 名前は sruru に登録した表示名（なければサービスの名前）
            LinkServiceDto(c.provider, names.getOrElse(c.provider, kinds(c.provider).name), c.url, t.isDefined)
          )
        )
      ).flatMap(Ok(_))
    )

  /** 本人のトークンでリンク先の名前をまとめて読む（60秒キャッシュ。見られないものも「なし」として覚える）。トークンが失効していたら連携を外す。 */
  private def postIntegrationTitles(req: Request[IO], p: String): IO[Response[IO]] =
    authed(req)(s =>
      body[LinkTitlesReq](req) { r =>
        val ids = r.ids.distinct
        if ids.size > 100 then err(ErrorCode.LinkTitlesTooMany)
        else
          (links.get(p), kinds(p).lookup) match {
            case (None, _) => Ok(LinkTitlesDto(Nil, connected = false))
            case (Some(_), None) =>
              store.token(s.user.id, p).flatMap(t => Ok(LinkTitlesDto(Nil, connected = t.isDefined)))
            case (Some(l), Some(q)) =>
              titles.lookup(l, s.user.id, ids, q).flatMap {
                case Right(ts) => Ok(LinkTitlesDto(ts, connected = true))
                case Left(LinkFailure.NotConnected | LinkFailure.Expired) => Ok(LinkTitlesDto(Nil, connected = false))
                case Left(LinkFailure.Rejected(code)) =>
                  err(ErrorCode.LinkServiceUnreachable, s"$p に問い合わせできませんでした: $p が $code を返しました")
                // 例外の文言（内部の URL・ホスト名）はログにだけ出す
                case Left(LinkFailure.Unreachable(e)) =>
                  sbirds.observe.Log.report(ErrorCode.LinkServiceUnreachable, s"$p: $e", e) *>
                    err(ErrorCode.LinkServiceUnreachable, s"$p に問い合わせできませんでした（${e.getClass.getSimpleName}）")
              }
          }
      }
    )
}

object LinkServiceRoutes {

  /** リンク先の名前の覚え（(サービス, ユーザー, ID) → (期限, 名前)）。 */
  type Cache = LinkTitles[UUID, LinkTitleDto]

  def newCache: IO[Cache] = LinkTitles.create[UUID, LinkTitleDto]

  /** リンク先の名前の問い合わせ: API、応答の配列の名前、1件の読み方（送る配列は ids）。 */
  private def lookup(path: String, listKey: String, parse: Json => Option[LinkTitleDto]) =
    LinkTitles.Query[UUID, LinkTitleDto](path, "ids", listKey, parse, _.id)

  /** サービスごとの違い: 表示名、求めるスコープ、名前の問い合わせ（stui は通知を送るだけなので持たない）。 */
  final case class Kind(name: String, scope: String, lookup: Option[LinkTitles.Query[UUID, LinkTitleDto]])

  private def field[A: Decoder](j: Json, k: String): Option[A] = j.hcursor.get[A](k).toOption

  /** skiwi: {"pages":[{"id","workspaceId","title","icon"}]} */
  private def skiwiPage(j: Json): Option[LinkTitleDto] =
    (field[UUID](j, "id"), field[String](j, "title")).mapN((id, t) =>
      LinkTitleDto(id, t, field[Option[String]](j, "icon").flatten.orElse(Some("📄")))
    )

  /** skawau: {"files":[{"id","name","folder"}]} */
  private def skawauFile(j: Json): Option[LinkTitleDto] =
    (field[UUID](j, "id"), field[String](j, "name")).mapN((id, n) =>
      LinkTitleDto(id, n, Some(fileIcon(n, field[Boolean](j, "folder").contains(true))))
    )

  /** ファイル名の拡張子から選ぶアイコン。 */
  def fileIcon(name: String, folder: Boolean): String =
    if folder then "📁"
    else {
      val ext = name.split('.').toList match {
        case _ :: rest if rest.nonEmpty => rest.last.toLowerCase
        case _ => ""
      }
      ext match {
        case "png" | "jpg" | "jpeg" | "gif" | "webp" | "svg" | "bmp" | "heic" => "🖼️"
        case "pdf" => "📕"
        case "doc" | "docx" | "odt" | "rtf" => "📝"
        case "xls" | "xlsx" | "ods" | "csv" => "📊"
        case "ppt" | "pptx" | "odp" => "📽️"
        case "mp4" | "mov" | "webm" | "mkv" | "avi" => "🎬"
        case "mp3" | "wav" | "m4a" | "ogg" | "flac" => "🎵"
        case "zip" | "gz" | "tgz" | "7z" | "rar" | "tar" => "🗜️"
        case _ => "📄"
      }
    }

  val kinds: Map[String, Kind] = Map(
    "skiwi" -> Kind("skiwi", "read", Some(lookup("/api/pages/lookup", "pages", skiwiPage))),
    "skawau" -> Kind("skawau", "read", Some(lookup("/api/files/lookup", "files", skawauFile))),
    "stui" -> Kind("stui", "read write", None)
  )

  /** 許可を求めるスコープ。 */
  def scopeOf(p: String): String = kinds.get(p).fold("read")(_.scope)

  /** 環境変数を読む順。 */
  val providers: List[String] = List("skiwi", "skawau", "stui")
}
