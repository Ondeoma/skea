package skea.api

import cats.syntax.all.*
import io.circe.syntax.*
import org.http4s.*
import skea.shared.*

import java.util.UUID

/** コメントのリアクション（絵文字 1 つか、登録したカスタム絵文字）. DB を使う（ApiDbSuite）. */
class ReactionSpec extends ApiDbSuite {

  withEnv("リアクション: 分類にない絵文字（🙇 など）も 1 つなら付けられ、文字や 2 つ並べたもの・無いカスタム絵文字は断る") { env =>
    val pkey = "R" + UUID.randomUUID().toString.filter(_.isLetter).toUpperCase.take(6)
    for {
      a <- env.user("反応 花子")
      (adm, at) = a
      _ <- env.users.update(adm.id, Some(true), None)
      p <- env.post(at, "/api/projects", CreateProjectReq(pkey, "反応", None).asJson)
      pid = p._2.hcursor.get[UUID]("id").toOption.get
      t <- env.post(at, s"/api/projects/$pid/tasks", CreateTaskReq("確認").asJson).map(_._2.as[TaskDto].toOption.get)
      c <- env.post(at, s"/api/tasks/${t.id}/comments", CommentReq("見ました".asJson).asJson)
      cid = c._2.hcursor.get[UUID]("id").toOption.get
      react = (e: String) => env.post(at, s"/api/comments/$cid/reactions", ReactionReq(e).asJson)
      _ <- List("👍", "🙇", "🙇‍♂️", "👍🏽", "🇯🇵").traverse_(e => react(e).map(r => assertEquals(r._1, Status.Ok, e)))
      _ <- List("a", "👍👍", "🙇a", ":nai_emoji:").traverse_(e =>
        react(e).map(r => assertEquals(r._1, Status.BadRequest, e))
      )
      last <- react("🎉").map(_._2.as[List[ReactionDto]].toOption.get.map(_.emoji))
      _ = assertEquals(last.toSet, Set("👍", "🙇", "🙇‍♂️", "👍🏽", "🇯🇵", "🎉"))
    } yield ()
  }
}
