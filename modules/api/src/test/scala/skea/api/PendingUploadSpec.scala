package skea.api

import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import skea.shared.*

import java.util.UUID

/** ボードなどのタスクの作成のモーダルで、説明に貼った画像: 作る前は本人だけが見られ、作るとタスクの添付になる。 */
class PendingUploadSpec extends ApiDbSuite {

  private val png = Array[Byte](-119, 80, 78, 71, 13, 10, 26, 10, 1, 2, 3)

  private def imgDoc(src: String) = Json.obj(
    "type" -> "doc".asJson,
    "content" -> Json.arr(
      Json.obj(
        "type" -> "paragraph".asJson,
        "content" -> Json.arr(Json.obj("type" -> "text".asJson, "text" -> "画面です".asJson))
      ),
      Json.obj("type" -> "image".asJson, "attrs" -> Json.obj("src" -> src.asJson, "alt" -> "画面".asJson))
    )
  )

  withEnv("タスクの作成: 説明に貼った画像は作るとタスクの添付になり、閲覧だけの人は貼れない") { env =>
    for {
      a <- env.user("作る人")
      (owner, ot) = a
      b <- env.user("見るだけの人")
      (viewer, vt) = b
      key = "P" + UUID.randomUUID().toString.filter(_.isLetterOrDigit).toUpperCase.take(8)
      pid <- env.projects.create(key, "貼り付け", "", owner.id).map(_.toOption.get)
      _ <- env.put(ot, s"/api/projects/$pid/members", SetMemberReq(viewer.id, Roles.View).asJson)
      _ <- env.upload(vt, s"/api/projects/$pid/uploads", "画面.png", MediaType.image.png, png).map(r =>
        assertEquals(r._1, Status.Forbidden, "閲覧だけの人は貼れない")
      )
      up <- env.upload(ot, s"/api/projects/$pid/uploads", "画面.png", MediaType.image.png, png)
      _ = assertEquals(up._1, Status.Created)
      url = up._2.hcursor.get[String]("url").toOption.get
      id = up._2.hcursor.get[UUID]("id").toOption.get
      _ = assertEquals(url, s"/api/uploads/$id")
      _ <- env.get(ot, url).map(r => assertEquals(r._1, Status.Ok, "置いた本人は見られる"))
      _ <- env.get(vt, url).map(r => assertEquals(r._1, Status.NotFound, "ほかの人には見えない"))
      cr <- env.post(ot, s"/api/projects/$pid/tasks", CreateTaskReq("画面が崩れる", Some(imgDoc(url))).asJson)
      _ = assertEquals(cr._1, Status.Created)
      k = cr._2.hcursor.get[String]("key").toOption.get
      list <- env.get(ot, s"/api/tasks/$k/attachments").map(_._2.as[List[AttachmentDto]].toOption.get)
      _ = assertEquals(list.map(_.id), List(id))
      t <- env.tasks.coreByKey(k).map(_.get)
      _ = assert(t.description.exists(_.noSpaces.contains(s"/api/attachments/$id")), "説明は添付の URL になる")
      _ <- env.get(ot, url).map(r => assertEquals(r._1, Status.NotFound, "一時置き場からは消える"))
    } yield ()
  }

  withEnv("コメント: 付けたファイルは、送信（編集の保存）をするまで添付にならない。内部メモのものは内部の添付になる") { env =>
    for {
      a <- env.user("エージェント")
      (agent, at) = a
      r <- env.user("ユーザ")
      (req, rt) = r
      key = "C" + UUID.randomUUID().toString.filter(_.isLetterOrDigit).toUpperCase.take(8)
      pid <- env.projects.create(key, "窓口", "", agent.id).map(_.toOption.get)
      _ <- env.put(at, s"/api/projects/$pid/helpdesk", HelpdeskSettingsReq(true, false, Nil).asJson)
      _ <- env.put(at, s"/api/projects/$pid/members", SetMemberReq(req.id, Roles.Requester).asJson)
      k <- env.post(rt, s"/api/help/projects/$pid/tasks", HelpRequestReq("問い合わせ", None).asJson)
        .map(_._2.hcursor.get[String]("key").toOption.get)
      put = (t: String, path: String) =>
        env.upload(t, path, "画面.png", MediaType.image.png, png).map { u =>
          assertEquals(u._1, Status.Created)
          (u._2.hcursor.get[UUID]("id").toOption.get, u._2.hcursor.get[String]("url").toOption.get)
        }
      atts = env.get(at, s"/api/tasks/$k/attachments").map(_._2.as[List[AttachmentDto]].toOption.get)
      seen = env.get(rt, s"/api/help/tasks/$k").map(_._2.as[HelpTaskDetailDto].toOption.get)

      // 窓口の返信
      f1 <- put(rt, s"/api/help/projects/$pid/uploads")
      _ <- atts.map(l => assertEquals(l, Nil, "送信する前は添付にならない"))
      _ <- env.get(at, s"/api/uploads/${f1._1}").map(x => assertEquals(x._1, Status.NotFound, "本人だけが見られる"))
      _ <- env.post(at, s"/api/tasks/$k/comments", CommentReq(imgDoc(f1._2)).asJson).map(x =>
        assertEquals(x._1, Status.BadRequest, "ほかの人のファイルは付けられない")
      )
      _ <- env.post(rt, s"/api/help/tasks/$k/comments", CommentReq(imgDoc(f1._2)).asJson).map(x =>
        assertEquals(x._1, Status.Created)
      )
      _ <- atts.map(l => assertEquals(l.map(x => (x.id, x.internal)), List((f1._1, false))))
      d1 <- seen
      _ = assert(d1.comments.last.html.contains(s"/api/help/attachments/${f1._1}"), d1.comments.last.html)

      // 内部メモに付けたものは、"ユーザ"に見えない
      f2 <- put(at, s"/api/projects/$pid/uploads")
      memo <- env.post(at, s"/api/tasks/$k/comments", CommentReq(imgDoc(f2._2), Some(true)).asJson)
      _ = assertEquals(memo._1, Status.Created)
      _ <- atts.map(l => assertEquals(l.find(_.id == f2._1).map(_.internal), Some(true)))
      _ <- seen.map(d => assertEquals(d.attachments.map(_.id), List(f1._1)))
      _ <- env.get(rt, s"/api/help/attachments/${f2._1}").map(x => assertEquals(x._1, Status.NotFound))

      // 編集で足したものは、保存したときに添付になる
      f3 <- put(at, s"/api/projects/$pid/uploads")
      cid = memo._2.hcursor.get[UUID]("id").toOption.get
      _ <- env.put(at, s"/api/comments/$cid", CommentReq(imgDoc(f3._2)).asJson).map(x => assertEquals(x._1, Status.Ok))
      _ <- atts.map(l => assertEquals(l.find(_.id == f3._1).map(_.internal), Some(true)))

      // もう添付になったものを貼り直しても送れるが、無いファイルは断る
      _ <- env.post(rt, s"/api/help/tasks/$k/comments", CommentReq(imgDoc(f1._2)).asJson).map(x =>
        assertEquals(x._1, Status.Created)
      )
      _ <- env.post(at, s"/api/tasks/$k/comments", CommentReq(imgDoc(s"/api/uploads/${UUID.randomUUID()}")).asJson)
        .map(x => assertEquals(x._1, Status.BadRequest))

      // 書いている間に削除された添付へのリンクは送れない。送った後に削除されたものは、残したまま編集できる
      quote = imgDoc(s"/api/attachments/${f3._1}")
      said <- env.post(at, s"/api/tasks/$k/comments", CommentReq(quote).asJson)
      _ = assertEquals(said._1, Status.Created)
      _ <- env.delete(at, s"/api/attachments/${f3._1}")
      _ <- env.post(at, s"/api/tasks/$k/comments", CommentReq(quote).asJson).map(x =>
        assertEquals(x._1, Status.BadRequest, "削除された添付へのリンクは断る")
      )
      _ <- env.put(at, s"/api/comments/${said._2.hcursor.get[UUID]("id").toOption.get}", CommentReq(quote).asJson)
        .map(x => assertEquals(x._1, Status.Ok))
    } yield ()
  }

  withEnv("一時置き場: 期限を過ぎたものは消すが、コメントの下書きに残っているものは消さない") { env =>
    for {
      a <- env.user("書く人")
      (owner, ot) = a
      key = "D" + UUID.randomUUID().toString.filter(_.isLetterOrDigit).toUpperCase.take(8)
      pid <- env.projects.create(key, "下書き", "", owner.id).map(_.toOption.get)
      k <- env.post(ot, s"/api/projects/$pid/tasks", CreateTaskReq("タスク").asJson)
        .map(_._2.hcursor.get[String]("key").toOption.get)
      up = env.upload(ot, s"/api/projects/$pid/uploads", "画面.png", MediaType.image.png, png)
        .map(_._2.hcursor.get[String]("url").toOption.get)
      kept <- up
      unused <- up
      t <- env.tasks.coreByKey(k).map(_.get)
      _ <- env.tasks.saveDraft(owner.id, t.id, imgDoc(kept))
      _ <- env.help.purgePending(Some(owner.id), java.time.Instant.now().plusSeconds(60))
      _ <- env.get(ot, kept).map(r => assertEquals(r._1, Status.Ok, "下書きのものは残る"))
      _ <- env.get(ot, unused).map(r => assertEquals(r._1, Status.NotFound, "使われなかったものは消える"))
    } yield ()
  }
}
