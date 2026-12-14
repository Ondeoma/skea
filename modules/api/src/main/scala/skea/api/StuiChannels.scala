package skea.api

import sbirds.db.*
import sbirds.links.{IntegrationTokenStore, LinkClient, LinkFailure, StuiClient, StuiMessage}

import sbirds.shared.AppError

import cats.effect.*
import org.http4s.client.Client
import skea.auth.SecretBox
import skea.core.*
import skea.shared.*

import java.util.UUID
import scala.concurrent.duration.*

/**
 * stui のチャンネルへの投稿（プロジェクトの通知. docs/stui-integration.md）。設定した人が stui と OAuth で連携したトークンで、
 * その人が参加しているチャンネルに、stui のボット「skea」として投稿する（POST /api/apps/notify の channel）。
 * 呼び出しは sbirds.links の StuiClient。
 */
final class StuiChannels(tokens: IntegrationTokenStore, http: Client[IO], box: SecretBox, cfg: ApiConfig) {

  private val Provider = "stui"

  private val client: Option[StuiClient] =
    cfg.linkServices.find(_.provider == Provider).map(c => new StuiClient(new LinkClient(c.config, http, tokens, box)))

  def configured: Boolean = client.isDefined

  def connected(userId: UUID): IO[Boolean] = client.fold(IO.pure(false))(_.link.connected(userId))

  /** 投稿先に選べるチャンネル（参加している公開・非公開のもの. アーカイブしたものは除く. admin はチャンネルの管理者）。連携していなければ Left。 */
  def channels(userId: UUID): IO[Either[AppError, List[StuiChannelDto]]] =
    client match {
      case None => IO.pure(Left(AppError(ErrorCode.StuiNotConfigured)))
      case Some(c) =>
        c.channels(userId, 10.seconds).map {
          case Right(cs) => Right(cs.map(x => StuiChannelDto(x.id, x.name, x.kind, x.admin)))
          case Left(LinkFailure.NotConnected) => Left(AppError(ErrorCode.StuiNotConnected))
          case Left(LinkFailure.Expired) => Left(AppError(ErrorCode.StuiConnectionExpired))
          case Left(LinkFailure.Rejected(code)) =>
            Left(AppError(ErrorCode.StuiChannelsUnreadable, Some(s"stui のチャンネルを読めませんでした（HTTP $code）")))
          case Left(LinkFailure.Unreachable(_)) => Left(AppError(ErrorCode.StuiUnreachable))
        }
    }

  /**
   * 本人の連携で、チャンネルに受信 Webhook を作る（チャンネルの管理者だけが作れる）。(受信 Webhook の ID, 送る URL)。
   * 送る URL は、設定した stui のサーバーの URL（STUI_INTERNAL_URL）に /hooks/{トークン} を付けたもの（応答の URL のホストには送らない）。
   */
  def createHook(userId: UUID, channelId: String, name: String): IO[Either[String, (String, String)]] =
    client.fold(IO.pure(Left("stui との連携が設定されていません")))(_.createHook(userId, channelId, name, "skea"))

  /** 作った受信 Webhook を消す（作った人の連携で. 消せなくても続ける）。 */
  def deleteHook(userId: UUID, hookId: String): IO[Unit] = client.fold(IO.unit)(_.deleteHook(userId, hookId))

  /** stui の受信 Webhook に送る（トークンは使わない. URL が鍵）。 */
  def postHook(url: String, m: ChatMessage.Message): IO[(OutboxResult, Option[Int])] =
    StuiClient.postHook(http, url, StuiMessage(m.title, m.text, m.url), "skea").flatTap((r, _) =>
      Integrations.called("stui.hook", result(r))
    )

  private def result(r: OutboxResult): String = r match {
    case OutboxResult.Sent => "ok"
    case _: OutboxResult.Retry => "retry"
    case _ => "skip"
  }

  /** チャンネルに投稿する（Webhook の送信のワーカーから）。 */
  def post(ownerId: Option[UUID], channelId: String, m: ChatMessage.Message): IO[(OutboxResult, Option[Int])] =
    (client, ownerId) match {
      case (None, _) => IO.pure((OutboxResult.Skip("stui との連携が設定されていません（STUI_URL など）"), None))
      case (_, None) => IO.pure((OutboxResult.Skip("設定した人がいません（設定し直してください）"), None))
      case (_, _) if channelId.isEmpty => IO.pure((OutboxResult.Skip("チャンネルが選ばれていません"), None))
      case (Some(c), Some(owner)) =>
        c.send(owner, StuiMessage(m.title, m.text, m.url), Some(channelId)).map {
          case Right(code) => (OutboxResult.Sent, Some(code))
          case Left(LinkFailure.NotConnected) =>
            (OutboxResult.Skip("設定した人が stui との連携を外しています（設定し直してください）"), None)
          // トークンが失効している: 連携を外す（設定した人が連携し直すまで送れない. LinkClient が消す）
          case Left(LinkFailure.Expired) =>
            (OutboxResult.Skip("stui との連携が切れています（設定した人が連携し直してください）"), Some(401))
          case Left(LinkFailure.Rejected(403)) =>
            (OutboxResult.Skip("このチャンネルには投稿できません（設定した人がチャンネルを抜けたかもしれません）"), Some(403))
          case Left(f) => StuiClient.outcome(f)
        }.flatTap((r, _) => Integrations.called("stui.channel", result(r)))
    }
}
