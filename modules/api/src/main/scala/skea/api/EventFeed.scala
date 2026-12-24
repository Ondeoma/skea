package skea.api

import cats.effect.*
import cats.syntax.all.*
import fs2.Stream
import sbirds.db.FeedLoop
import sbirds.http.FeedHub
import sbirds.observe.Log
import skea.core.ErrorCode
import skea.db.*

import java.util.UUID
import scala.concurrent.duration.*

/** 変更の配信（SSE）。1秒ごとに新しい変更履歴と通知を DB で確かめ（FeedLoop）、そのノードにつないでいる画面へ知らせる（FeedHub）。 */
final class EventFeed(tasks: TaskStore, hub: FeedHub[FeedItem]) {

  def loop: IO[Nothing] =
    FeedLoop.run(1.second, tasks.latestEvent, tasks.eventsAfter, _._1, tasks.notifiedWithin)(
      _.groupMapReduce(_._2)(_._1)(math.max).toList.traverse_((k, id) => hub.publish(FeedItem.Changed(k, id))),
      _.traverse_(u => hub.publishTo(u, FeedItem.Notified(u))),
      e => Log.report(ErrorCode.EventFeedFailed, e.toString, e)
    )

  /** 購読する。接続が多すぎれば None。 */
  def subscribe(user: UUID): IO[Option[Stream[IO, FeedItem]]] = hub.subscribe(user)
}
