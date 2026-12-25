package skea.api

import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import skea.shared.*

import java.util.UUID

/** タスクの種類（どれも保存でき、検索できる）と、本文の文字の色. DB を使う（ApiDbSuite）. */
class TaskTypeSpec extends ApiDbSuite {

  withEnv("種類: 画面で選べるものはすべて保存でき、「調査依頼」は日本語でも検索できる") { env =>
    for {
      (_, at) <- admin(env)
      pid <- project(env, at)
      made <- TaskType.all.traverse(t =>
        env.post(at, s"/api/projects/$pid/tasks", CreateTaskReq(s"種類 $t", taskType = Some(t)).asJson)
          .map((s, j) => (s, j.as[TaskDto].toOption.map(_.taskType)))
      )
      _ = assertEquals(made, TaskType.all.map(t => (Status.Created, Some(t))))
      hits <- env.get(at, s"/api/search?projectId=$pid&q=type:%E8%AA%BF%E6%9F%BB%E4%BE%9D%E9%A0%BC")
        .map(_._2.as[SearchResultDto].toOption.get.hits)
      _ = assertEquals(hits.map(_.task.taskType), List(TaskType.Investigation))
    } yield ()
  }

  withEnv("本文の文字の色: 決めた色名だけを表示の HTML に出し、編集用の本文にはそのまま残す") { env =>
    val doc = Json.obj(
      "type" -> "doc".asJson,
      "content" -> List(Json.obj(
        "type" -> "paragraph".asJson,
        "content" -> List("red", "x\" onclick=\"y").map(c =>
          Json.obj("type" -> "text".asJson, "text" -> "字".asJson, "color" -> c.asJson)
        ).asJson
      )).asJson
    )
    for {
      (_, at) <- admin(env)
      pid <- project(env, at)
      t <- env.post(at, s"/api/projects/$pid/tasks", Json.obj("title" -> "色".asJson, "description" -> doc))
        .map(_._2.as[TaskDto].toOption.get)
      d <- env.get(at, s"/api/tasks/${t.key}").map(_._2.as[TaskDetailDto].toOption.get)
      _ = assertEquals(d.descriptionHtml, """<p><span data-fg="red">字</span>字</p>""")
      _ = assertEquals(d.description, Some(doc))
    } yield ()
  }

  private def admin(env: Env) =
    env.user("種類 一郎").flatTap((u, _) => env.users.update(u.id, Some(true), None))

  private def project(env: Env, token: String) =
    env.post(token, "/api/projects", CreateProjectReq(TestKeys.project("T"), "種類", None).asJson)
      .map(_._2.hcursor.get[UUID]("id").toOption.get)
}
