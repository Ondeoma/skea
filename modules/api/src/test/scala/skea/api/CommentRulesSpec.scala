package skea.api

import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import skea.shared.*

import java.util.UUID

/** 自分のコメントの編集・削除（エージェントと"ユーザ"で別の設定）と、窓口でのリアクション. DB を使う（ApiDbSuite）. */
class CommentRulesSpec extends ApiDbSuite {

  private def text(s: String): Json = CommentReq(s.asJson).asJson

  withEnv("コメントの編集・削除は、エージェントと\"ユーザ\"で別の設定に従い、自分のものだけ。窓口のリアクションは双方ができる") { env =>
    val key = TestKeys.project("C")
    def rules(at: String, pid: UUID, edit: Boolean, delete: Boolean) = env.call(
      at,
      Method.PATCH,
      s"/api/projects/$pid",
      Some(UpdateProjectReq(None, None, None, None, None, Some(edit), Some(delete)).asJson)
    )
    def helpRules(at: String, pid: UUID, edit: Boolean, delete: Boolean) = env.put(
      at,
      s"/api/projects/$pid/helpdesk",
      HelpdeskSettingsReq(
        true,
        false,
        Nil,
        requesterCommentEdit = Some(edit),
        requesterCommentDelete = Some(delete)
      ).asJson
    )
    def cidOf(r: (Status, Json)) = r._2.hcursor.get[UUID]("id").toOption.get
    for {
      o <- env.user("持ち主 花子")
      (owner, ot) = o
      a <- env.user("担当 三郎")
      (agent, at) = a
      r <- env.user("問い合わせ 四郎")
      (req, rt) = r
      x <- env.user("ほか 五郎")
      (other, xt) = x
      pid <- env.projects.create(key, "コメントの規則", "", owner.id).map(_.toOption.get)
      _ <- env.put(ot, s"/api/projects/$pid/helpdesk", HelpdeskSettingsReq(true, false, Nil).asJson)
      _ <- env.put(ot, s"/api/projects/$pid/members", SetMemberReq(agent.id, "edit").asJson)
      _ <- env.put(ot, s"/api/projects/$pid/members", SetMemberReq(req.id, Roles.Requester).asJson)
      _ <- env.put(ot, s"/api/projects/$pid/members", SetMemberReq(other.id, Roles.Requester).asJson)
      c <- env.post(rt, s"/api/help/projects/$pid/tasks", HelpRequestReq("質問", None).asJson)
      tkey = c._2.hcursor.get[String]("key").toOption.get
      help = s"/api/help/tasks/$tkey"
      detail = (t: String) => env.get(t, help).map(_._2.as[HelpTaskDetailDto].toOption.get)
      del = (t: String, url: String) => env.call(t, Method.DELETE, url, None)
      mine <- env.post(rt, s"$help/comments", text("ユーザの返信")).map(cidOf)
      reply <- env.post(at, s"/api/tasks/$tkey/comments", text("エージェントの返信")).map(cidOf)
      memo <- env.post(at, s"/api/tasks/$tkey/comments", CommentReq("内部".asJson, Some(true)).asJson).map(cidOf)

      // "ユーザ"が内部メモの添付の URL を返信に書いても、添付は公開にならない（エージェントが書けば公開になる）
      t <- env.get(at, s"/api/tasks/$tkey").map(_._2.as[TaskDetailDto].toOption.get.task)
      file <- env.tasks.addAttachment(t.id, s"test/$tkey", "社内.png", 10, "image/png", "", agent.id, internal = true)
      image = Json.obj(
        "type" -> "doc".asJson,
        "content" -> Json.arr(Json.obj(
          "type" -> "image".asJson,
          "attrs" -> Json.obj("src" -> s"/api/attachments/$file".asJson)
        ))
      )
      isInternal = env.tasks.attachment(file).map(_.exists(_.internal))
      shown <- env.post(rt, s"$help/comments", CommentReq(image).asJson)
      _ = assert(shown._1.isSuccess, shown._2.noSpaces)
      _ <- isInternal.map(assertEquals(_, true))
      // 閲覧だけのエージェントは、窓口からも返信できない
      v <- env.user("見るだけ 六子")
      (viewer, vt) = v
      _ <- env.put(ot, s"/api/projects/$pid/members", SetMemberReq(viewer.id, "view").asJson)
      _ <- env.post(vt, s"$help/comments", text("だめ")).map(r => assertEquals(r._1, Status.Forbidden))
      pub <- env.post(at, s"/api/tasks/$tkey/comments", CommentReq(image).asJson)
      _ = assert(pub._1.isSuccess, pub._2.noSpaces)
      _ <- isInternal.map(assertEquals(_, false))
      _ <- List(shown, pub).traverse_(r => env.delete(ot, s"/api/comments/${cidOf(r)}"))

      // 既定: エージェントはでき、"ユーザ"はできない
      d0 <- detail(rt)
      _ = assertEquals((d0.canEditComments, d0.canDeleteComments), (false, false))
      e0 <- detail(at)
      _ = assertEquals((e0.canEditComments, e0.canDeleteComments), (true, true))
      _ <- env.put(rt, s"$help/comments/$mine", text("直した")).map(r => assertEquals(r._1, Status.Forbidden))
      _ <- del(rt, s"$help/comments/$mine").map(r => assertEquals(r._1, Status.Forbidden))
      _ <- env.put(at, s"/api/comments/$reply", text("直した返信")).map(r => assertEquals(r._1, Status.Ok))

      // "ユーザ"に編集だけを許す: 自分のものだけ編集でき、削除はできない. 内部メモは無いものとする
      _ <- helpRules(ot, pid, edit = true, delete = false)
      d1 <- detail(rt)
      _ = assertEquals((d1.canEditComments, d1.canDeleteComments), (true, false))
      ok <- env.put(rt, s"$help/comments/$mine", text("直した"))
      _ = assertEquals(ok._1, Status.Ok, ok._2.noSpaces)
      _ = assert(ok._2.as[CommentDto].toOption.exists(_.html.contains("直した")))
      _ <- del(rt, s"$help/comments/$mine").map(r => assertEquals(r._1, Status.Forbidden))
      _ <- env.put(rt, s"$help/comments/$reply", text("他人")).map(r => assertEquals(r._1, Status.Forbidden))
      _ <- env.put(rt, s"$help/comments/$memo", text("内部")).map(r => assertEquals(r._1, Status.NotFound))
      _ <- env.put(xt, s"$help/comments/$mine", text("見えない")).map(r => assertEquals(r._1, Status.NotFound))
      _ <- env.put(rt, s"/api/comments/$mine", text("窓口の外")).map(r => assertEquals(r._1, Status.NotFound))

      // エージェントを止めても、"ユーザ"の設定は変わらない（窓口からでも同じ）
      _ <- rules(ot, pid, edit = false, delete = false).map(r => assert(r._1.isSuccess, r._2.noSpaces))
      _ <- env.put(at, s"/api/comments/$reply", text("また")).map(r => assertEquals(r._1, Status.Forbidden))
      _ <- env.put(at, s"$help/comments/$reply", text("また")).map(r => assertEquals(r._1, Status.Forbidden))
      _ <- del(at, s"/api/comments/$reply").map(r => assertEquals(r._1, Status.Forbidden))
      _ <- env.put(rt, s"$help/comments/$mine", text("また直した")).map(r => assertEquals(r._1, Status.Ok))

      // リアクション: 双方が付けられ、外せる. 内部メモ・見えない問い合わせには付けられない
      react = (t: String, cid: UUID, e: String) => env.post(t, s"$help/comments/$cid/reactions", ReactionReq(e).asJson)
      _ <- react(rt, reply, "👍").map(r => assertEquals(r._1, Status.Ok, r._2.noSpaces))
      both <- react(at, reply, "👍").map(_._2.as[List[ReactionDto]].toOption.get)
      _ = assertEquals(both.map(x => x.emoji -> x.users.map(_.id).toSet), List("👍" -> Set(req.id, agent.id)))
      d2 <- detail(rt)
      _ = assertEquals(d2.comments.find(_.id == reply).map(_.reactions.map(_.emoji)), Some(List("👍")))
      _ <- react(rt, reply, "だめ").map(r => assertEquals(r._1, Status.BadRequest))
      _ <- react(rt, memo, "👍").map(r => assertEquals(r._1, Status.NotFound))
      _ <- react(xt, reply, "👍").map(r => assertEquals(r._1, Status.NotFound))
      left <- env.call(rt, Method.DELETE, s"$help/comments/$reply/reactions?emoji=%F0%9F%91%8D", None)
      _ = assertEquals(
        left._2.as[List[ReactionDto]].toOption.get.flatMap(_.users.map(_.id)),
        List(agent.id),
        left._2.noSpaces
      )

      // 削除を許す. 管理者は設定によらず、ほかの人のものも削除できる
      _ <- helpRules(ot, pid, edit = true, delete = true)
      _ <- del(rt, s"$help/comments/$mine").map(r => assertEquals(r._1, Status.NoContent))
      _ <- del(ot, s"/api/comments/$reply").map(r => assertEquals(r._1, Status.NoContent))
      d3 <- detail(rt)
      _ = assertEquals(d3.comments, Nil)
    } yield ()
  }
}
