package skea.api

import io.circe.Json
import io.circe.syntax.*
import cats.syntax.all.*
import org.http4s.*
import skea.shared.*

import java.util.UUID

/** 一覧で選んだタスクの一括編集（ラベルを足す・外す）と一括削除. DB を使う（ApiDbSuite）。 */
class BulkSpec extends ApiDbSuite {

  withEnv("一括編集: 優先度を変え、ラベルを足す・外す（ほかのラベルは残す）. 一括削除: 編集できるタスクだけ、子タスクも消す") { env =>
    val pkey = "B" + UUID.randomUUID().toString.filter(_.isLetter).toUpperCase.take(6)
    for {
      a <- env.user("一括 一郎")
      (adm, at) = a
      _ <- env.users.update(adm.id, Some(true), None)
      v <- env.user("閲覧 二郎")
      (viewer, vt) = v
      p <- env.post(at, "/api/projects", CreateProjectReq(pkey, "一括", None).asJson)
      pid = p._2.hcursor.get[UUID]("id").toOption.get
      _ <- env.put(at, s"/api/projects/$pid/members", SetMemberReq(viewer.id, Roles.View).asJson)
      l1 <- env.post(
        at,
        s"/api/projects/$pid/labels",
        LabelReq("既存", None).asJson
      ).map(_._2.hcursor.get[UUID]("id").toOption.get)
      l2 <- env.post(
        at,
        s"/api/projects/$pid/labels",
        LabelReq("追加", None).asJson
      ).map(_._2.hcursor.get[UUID]("id").toOption.get)
      t1 <- env.post(
        at,
        s"/api/projects/$pid/tasks",
        CreateTaskReq("一つ目", labelIds = List(l1)).asJson
      ).map(_._2.as[TaskDto].toOption.get)
      t2 <- env.post(at, s"/api/projects/$pid/tasks", CreateTaskReq("二つ目").asJson).map(_._2.as[TaskDto].toOption.get)
      c1 <- env.post(at, s"/api/projects/$pid/tasks", CreateTaskReq("一つ目の子", parentId = Some(t1.id)).asJson)
        .map(_._2.as[TaskDto].toOption.get)
      // ラベルを足す: 今のラベルに足す
      r1 <- env.post(
        at,
        "/api/tasks/bulk",
        BulkUpdateReq(List(t1.id, t2.id), Json.obj("priority" -> "high".asJson), List(l2)).asJson
      )
      _ = assertEquals(r1._2.hcursor.get[Int]("updated").toOption, Some(2))
      d1 <- env.get(at, s"/api/tasks/${t1.key}").map(_._2.as[TaskDetailDto].toOption.get)
      d2 <- env.get(at, s"/api/tasks/${t2.key}").map(_._2.as[TaskDetailDto].toOption.get)
      _ =
        assertEquals((d1.task.labelIds.toSet, d2.task.labelIds.toSet, d1.task.priority), (Set(l1, l2), Set(l2), "high"))
      // ラベルを外す: ほかのラベルは残す
      _ <- env.post(at, "/api/tasks/bulk", BulkUpdateReq(List(t1.id, t2.id), removeLabelIds = List(l2)).asJson)
      d1b <- env.get(at, s"/api/tasks/${t1.key}").map(_._2.as[TaskDetailDto].toOption.get)
      _ = assertEquals(d1b.task.labelIds, List(l1))
      // 空・閲覧だけの人は消せない
      e0 <- env.post(at, "/api/tasks/bulk-delete", BulkDeleteReq(Nil).asJson)
      _ = assertEquals((e0._1, e0._2.hcursor.get[String]("code").toOption), (Status.BadRequest, Some("SKEA-2051")))
      rv <- env.post(vt, "/api/tasks/bulk-delete", BulkDeleteReq(List(t2.id)).asJson)
      _ = assertEquals(rv._2.hcursor.get[Int]("deleted").toOption, Some(0))
      // 消す: 子タスクも消える
      rd <- env.post(at, "/api/tasks/bulk-delete", BulkDeleteReq(List(t1.id, t2.id)).asJson)
      _ = assertEquals(rd._2.hcursor.get[Int]("deleted").toOption, Some(2))
      g <- List(t1, t2, c1).traverse(t => env.get(at, s"/api/tasks/${t.key}").map(_._1))
      _ = assertEquals(g, List(Status.NotFound, Status.NotFound, Status.NotFound))
    } yield ()
  }
}
