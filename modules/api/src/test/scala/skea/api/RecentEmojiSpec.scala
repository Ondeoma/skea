package skea.api

import io.circe.syntax.*
import org.http4s.*
import org.http4s.implicits.uri
import sbirds.shared.RecentEmojiReq

/** 最近使った絵文字（サーバーに覚え、端末をまたいで同じものを出す）. DB を使う（ApiDbSuite）. */
class RecentEmojiSpec extends ApiDbSuite {

  withEnv("最近使った絵文字: 使ったものを先頭に覚え、端末の分はサーバーの分の後ろに足す. 本人の分だけ") { env =>
    def post(t: String, r: RecentEmojiReq) =
      env.post(t, "/api/me/recent-emojis", r.asJson).map(_._2.as[List[String]].toOption.get)
    def get(t: String) = env.get(t, "/api/me/recent-emojis").map(_._2.as[List[String]].toOption.get)
    for {
      a <- env.user("絵文字 一郎")
      b <- env.user("絵文字 二郎")
      at = a._2
      _ <- get(at).map(l => assertEquals(l, Nil))
      _ <-
        post(at, RecentEmojiReq(emojis = List("👍", "abc", ":ok_1:"))).map(l => assertEquals(l, List("👍", ":ok_1:")))
      _ <- post(at, RecentEmojiReq(emoji = Some("🎉")))
      _ <- post(at, RecentEmojiReq(emoji = Some("👍"))).map(l => assertEquals(l, List("👍", "🎉", ":ok_1:")))
      _ <- get(b._2).map(l => assertEquals(l, Nil))
      anon <- env.send(Request(Method.GET, uri"/api/me/recent-emojis"))
      _ = assertEquals(anon._1, Status.Unauthorized)
    } yield ()
  }
}
