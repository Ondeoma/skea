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
}
