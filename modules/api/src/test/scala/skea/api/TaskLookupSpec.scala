package skea.api

import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import skea.shared.*

import java.util.UUID

/** タスクIDからタイトル・種類・ステータスをまとめて引く（本文のタスクID・URL をリンクにするときに使う）. DB を使う（ApiDbSuite）. */
class TaskLookupSpec extends ApiDbSuite {

  withEnv("タスクIDの引き当て: 見られるタスクだけを返し、無いもの・見られないものは返さない") { env =>
    val pkey = TestKeys.project("L")
    for {
      a <- env.user("引く 一郎")
      (adm, at) = a
      _ <- env.users.update(adm.id, Some(true), None)
      p <- env.post(at, "/api/projects", CreateProjectReq(pkey, "引く", None).asJson)
      pid = p._2.hcursor.get[UUID]("id").toOption.get
      t <- env.post(at, s"/api/projects/$pid/tasks", CreateTaskReq("連携", taskType = Some(TaskType.Story)).asJson)
        .map(_._2.as[TaskDto].toOption.get)
      ask = (tk: String) =>
        env.post(tk, "/api/tasks/lookup", Json.obj("keys" -> List(t.key.toLowerCase, s"$pkey-999", "UTF-8").asJson))
      r <- ask(at)
      _ = assertEquals(r._1, Status.Ok)
      got = r._2.as[TaskLookupResult].toOption.get.tasks
      _ = assertEquals(
        got.map(x => (x.key, x.currentKey, x.title, x.taskType, x.status.category)),
        List((t.key, t.key, "連携", TaskType.Story, "todo"))
      )
      // プロジェクトのメンバーでない人には、あることも知らせない
      other <- env.user("よそ 二郎")
      n <- ask(other._2)
      _ = assertEquals((n._1, n._2.as[TaskLookupResult].toOption.map(_.tasks)), (Status.Ok, Some(Nil)))
    } yield ()
  }
}
