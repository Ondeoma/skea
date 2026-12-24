package skea.api

import cats.effect.*
import org.http4s.*
import sbirds.db.RecentEmojiStore
import sbirds.http.RecentEmojiEndpoints

import java.util.UUID

/** 最近使った絵文字（/api/me/recent-emojis. sbirds-lib の RecentEmojiEndpoints）。 */
final class RecentEmojiRoutes(store: RecentEmojiStore, val sessions: SessionAuth, val access: ProjectAccess)
  extends RecentEmojiEndpoints(store) with RouteSupport {

  protected def signedIn(req: Request[IO])(f: UUID => IO[Response[IO]]): IO[Response[IO]] =
    sessionOnly(req)(s => f(s.user.id))
}
