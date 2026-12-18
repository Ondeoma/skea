package skea.api

import sbirds.db.RecentEmojiStore
import sbirds.shared.RecentEmojiReq

import cats.effect.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*

/**
 * 最近使った絵文字（絵文字の選択画面の「最近」. 利用者ごとにサーバーに覚え、端末をまたいで同じものを出す）。
 * 画面（sbirds.web.RecentEmojis）だけが使うので、ログインした画面からだけ受け付ける（API キーでは使わない）。
 */
final class RecentEmojiRoutes(store: RecentEmojiStore, val sessions: SessionAuth, val access: ProjectAccess)
  extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "me" / "recent-emojis" => getRecentEmojis(req)
    case req @ POST -> Root / "api" / "me" / "recent-emojis" => postRecentEmojis(req)
  }

  private def getRecentEmojis(req: Request[IO]): IO[Response[IO]] =
    sessionOnly(req)(s => store.list(s.user.id).flatMap(Ok(_)))

  /** 使った絵文字を先頭に置くか、端末に覚えていた分をサーバーの分の後ろに足して、今の並びを返す. */
  private def postRecentEmojis(req: Request[IO]): IO[Response[IO]] =
    sessionOnly(req)(s => body[RecentEmojiReq](req)(r => store.update(s.user.id, r).flatMap(Ok(_))))
}
