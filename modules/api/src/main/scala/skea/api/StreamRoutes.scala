package skea.api

import sbirds.http.Sse
import sbirds.shared.AppError

import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import skea.core.*

import java.util.UUID

/** 画面に知らせる出来事（プロジェクトの変更、ユーザーへの通知）。 */
enum FeedItem {
  case Changed(
    projectId: UUID,
    eventId: Long)
  case Notified(
    userId: UUID)
}

final class StreamRoutes(feed: EventFeed, val sessions: SessionAuth, val access: ProjectAccess) extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "stream" => getStream(req)
  }

  /** 画面の変更の通知（projectId を付けるとそのプロジェクトの変更も）。届いたら画面が変更を取りに行く。 */
  private def getStream(req: Request[IO]): IO[Response[IO]] =
    authed(req) { s =>
      val pid = param(req, "projectId").flatMap(uuidOpt)
      pid.fold(IO.pure(Right(()): Either[AppError, Unit]))(p =>
        access.project(s, p, Role.View).map(_.void)
      ).flatMap {
        case Left(f) => fail(f)
        case _ =>
          feed.subscribe(s.user.id).flatMap {
            case None => err(ErrorCode.TooManyStreams)
            case Some(items) =>
              IO.pure(Sse.response("skea.sse.connections", sessions.fromRequest(req).map(_.isDefined))(items.collect {
                case FeedItem.Changed(p, id) if pid.contains(p) =>
                  Sse.event("change", Json.obj("latest" -> id.asJson))
                case FeedItem.Notified(u) if u == s.user.id => Sse.event("notify")
              }))
          }
      }
    }
}
