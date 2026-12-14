package skea.api

import sbirds.links.{IntegrationTokenStore, LinkClient, LinkFailure, StuiClient, StuiMessage}

import sbirds.observe.Log

import cats.effect.*
import cats.syntax.all.*
import org.http4s.client.Client
import skea.auth.SecretBox
import skea.core.*
import skea.db.*

import java.util.UUID

/**
 * 通知をチャット（stui）にも送る（docs/stui-integration.md）。連携したユーザーに、stui のボット「skea」からの DM として届く。
 * 通知の種類ごとに個人設定で止められる。トークンが失効していたら（401）連携を外す（sbirds.links の LinkClient）。
 */
final class ChatNotifier(tokens: IntegrationTokenStore,
                         users: UserStore,
                         http: Client[IO],
                         box: SecretBox,
                         cfg: ApiConfig) {

  private val Provider = "stui"

  private val client: Option[StuiClient] =
    cfg.linkServices.find(_.provider == Provider).map(c => new StuiClient(new LinkClient(c.config, http, tokens, box)))

  def send(userId: UUID, kind: String, title: String, text: String, link: String): IO[Unit] =
    client.traverse_ { c =>
      (c.link.connected(userId), users.chatWanted(userId, kind)).flatMapN((on, wanted) =>
        IO.whenA(on && wanted)(
          sbirds.observe.Telemetry.span("stui.notify", "kind" -> kind)(
            c.send(userId, StuiMessage(title, text, s"${cfg.publicUrl}$link")).flatMap {
              case Right(_) => Integrations.called(Provider, "ok")
              case Left(LinkFailure.Unreachable(e)) => IO.raiseError(e)
              case Left(LinkFailure.Rejected(code)) =>
                Integrations.called(Provider, "error") *> Log.report(ErrorCode.StuiNotifyRejected, s"HTTP $code")
              case Left(_) => Integrations.called(Provider, "error")
            }
          )
        )
      )
    }.handleErrorWith(e => Log.report(ErrorCode.StuiNotifyFailed, "", e))
}
