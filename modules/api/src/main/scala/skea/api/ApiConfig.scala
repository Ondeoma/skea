package skea.api

import scala.concurrent.duration.*

/** API の設定（Config が環境変数から作る）。version・attachments・mail は Main が起動のときに入れる（画面の client-config に出す）。 */
final case class ApiConfig(adminGroups: Set[String],
                           cookieSecure: Boolean,
                           publicUrl: String,
                           sessionTtl: FiniteDuration = 14.days,
                           cookieName: String = "skea_session",
                           devLogin: Boolean = false,
                           maxUploadBytes: Long = 100L * 1024 * 1024,
                           timezone: String = sbirds.http.TimeZones.Default,
                           webhookAllowHttp: Boolean = false,
                           version: String = "dev",
                           oauthClients: List[OAuthClient] = Nil,
                           linkServices: List[LinkService] = Nil,
                           attachments: Boolean = true,
                           mail: Boolean = true,
                           automationMailDomains: Set[String] = Set.empty,
                           customEmojiMax: Int = skea.db.EmojiStore.DefaultMax)

/**
 * OAuth で連携する外部サービス（skiwi・skawau: リンクに名前を出す、stui: 通知を送る）。相手に skea をクライアントとして登録しておく。
 * url は利用者のブラウザから見た URL（許可画面・貼られるリンク）、internalUrl はサーバーから呼ぶときの URL（省略時は url）。
 */
final case class LinkService(provider: String,
                             url: String,
                             clientId: String,
                             clientSecret: String,
                             internalUrl: Option[String] = None) {
  def server: String = internalUrl.getOrElse(url)

  /** sbirds.links の LinkClient の設定（スコープは連携先ごと. LinkServiceRoutes.kinds）。 */
  def config: sbirds.links.LinkConfig =
    sbirds.links.LinkConfig(provider, url, server, clientId, clientSecret, LinkServiceRoutes.scopeOf(provider))
}

/** 認可を求める外部のサービス（OAUTH_CLIENTS で登録する。sbirds.oauth.OAuthClient）。scopes は read・write（既定は read だけ）。 */
type OAuthClient = sbirds.oauth.OAuthClient
val OAuthClient = sbirds.oauth.OAuthClient
