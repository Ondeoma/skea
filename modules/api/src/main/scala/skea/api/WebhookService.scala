package skea.api

import sbirds.db.*
import sbirds.shared.AppError

import cats.effect.*
import org.http4s.*
import org.http4s.client.Client
import sbirds.links.Webhook
import skea.core.*
import skea.db.*
import skea.shared.*

import scala.concurrent.duration.*

/**
 * Webhook の送信（アウトボックスのワーカー）。本文に HMAC-SHA256 の署名を付ける。
 * 送信先が stui のチャンネル（kind = stui）なら、本文を文にして stui に投稿する（StuiChannels）。
 */
final class WebhookService(integ: IntegrationStore, http: Client[IO], cfg: ApiConfig, stui: StuiChannels) {

  def validUrl(u: String): Either[AppError, String] = {
    val t = u.trim
    if t.startsWith("https://") || (cfg.webhookAllowHttp && t.startsWith("http://")) then
      Uri.fromString(t).left.map(_ => AppError(ErrorCode.WebhookUrlInvalid)).map(_ => t)
    else
      Left(AppError(
        ErrorCode.WebhookUrlScheme,
        if cfg.webhookAllowHttp then "URL は http(s):// で始めてください" else "URL は https:// で始めてください"
      ))
  }

  /** 送る中身。本文は payload.noSpaces そのもので、署名もこの本文で計算する（sbirds.links.Webhook）。 */
  def outgoing(d: DeliveryRow): Webhook.Send = Webhook.Send(d.url, d.event, d.id.toString, d.payload.noSpaces, d.secret)

  def send(d: DeliveryRow): IO[(OutboxResult, Option[Int])] =
    if unreadable(d) then IO.pure((OutboxResult.Skip("送り先の URL か秘密の値を開けません（APP_SECRET を確かめてください）"), None))
    else if WebhookKind.isStui(d.kind) then {
      val m = ChatMessage.format(d.event, d.payload, cfg.publicUrl)
      sbirds.observe.Telemetry.span("webhook.deliver", "webhook.event" -> d.event, "webhook.kind" -> d.kind)(
        if d.kind == WebhookKind.StuiHook then stui.postHook(d.url, m)
        else stui.post(d.ownerId, d.channelId.getOrElse(""), m)
      )
    } else sendUrl(d)

  /** 暗号化した URL・秘密の値を開けなかった（store が空にする）. stui のチャンネルへの投稿は使わない. */
  private def unreadable(d: DeliveryRow): Boolean = d.kind match {
    case WebhookKind.Stui => false
    case WebhookKind.StuiHook => d.url.isEmpty
    case _ => d.url.isEmpty || d.secret.isEmpty
  }

  /** 今の文言を保つ（断ったときは OUTBOUND_ALLOW_HOSTS の案内、410 は HTTP 410 だけ）。 */
  private val wording = Webhook.Wording(rejected = NetGuard.message, gone = "HTTP 410")

  private def sendUrl(d: DeliveryRow): IO[(OutboxResult, Option[Int])] =
    // 宛先は送るたびに確かめる（http は NetGuard.client. 確かめた IP にそのままつなぐので、確かめた後に名前の向き先が変わっても内部へ送らない）
    sbirds.observe.Telemetry.span("webhook.deliver", "webhook.event" -> d.event)(
      Webhook.post(http, NetGuard.policy, "Skea", outgoing(d), wording = wording)
    ).flatTap {
      (r, _) =>
        Integrations.called(
          "webhook",
          r match {
            case OutboxResult.Sent => "ok"
            case _: OutboxResult.Retry => "retry"
            case _ => "skip"
          }
        )
    }

  def loop: IO[Nothing] =
    Periodic.run(10.seconds, 10.seconds, ErrorCode.WebhookWorkerFailed)(integ.processDeliveries(50)(send))

  def purgeLoop: IO[Nothing] =
    Periodic.run(1.hour, 24.hours, ErrorCode.WebhookPurgeFailed)(integ.purgeDeliveries(30))
}
