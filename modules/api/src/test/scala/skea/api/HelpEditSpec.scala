package skea.api

import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import skea.shared.*

import java.util.UUID

/** 窓口で、起票した"ユーザ"が問い合わせの件名・本文を編集する（プロジェクトの設定で許すとき. 既定は許さない）. DB を使う（ApiDbSuite）. */
class HelpEditSpec extends ApiDbSuite {

  private def doc(text: String): Json = Json.obj(
    "type" -> "doc".asJson,
    "content" -> Json.arr(Json.obj(
      "type" -> "paragraph".asJson,
      "content" -> Json.arr(Json.obj("type" -> "text".asJson, "text" -> text.asJson))
    ))
  )

  withEnv("件名・本文の編集: 既定はできない. 設定で許すと起票した本人だけが変えられ、窓口の画像の URL は添付の URL に戻す") { env =>
    def detail(t: String, key: String) =
      env.get(t, s"/api/help/tasks/$key").map(_._2.as[HelpTaskDetailDto].toOption.get)
    def patch(t: String, key: String, b: Json) = env.call(t, Method.PATCH, s"/api/help/tasks/$key", Some(b))
    def edit(t: String, key: String, d: Option[Json]) = patch(t, key, Json.obj("description" -> d.asJson))
    def rename(t: String, key: String, title: String) = patch(t, key, Json.obj("title" -> title.asJson))
    for {
      a <- env.user("窓口 三郎")
      (agent, at) = a
      r1 <- env.user("問い合わせ 四郎")
      (req1, rt) = r1
      key = "E" + UUID.randomUUID().toString.filter(_.isLetterOrDigit).toUpperCase.take(8)
      pid <- env.projects.create(key, "本文の編集", "", agent.id).map(_.toOption.get)
      _ <- env.put(at, s"/api/projects/$pid/helpdesk", HelpdeskSettingsReq(true, false, Nil).asJson)
      _ <- env.put(at, s"/api/projects/$pid/members", SetMemberReq(req1.id, Roles.Requester).asJson)
      c <- env.post(rt, s"/api/help/projects/$pid/tasks", HelpRequestReq("質問", Some(doc("はじめの本文"))).asJson)
      tkey = c._2.hcursor.get[String]("key").toOption.get
      // 既定はできない
      _ <- env.get(at, s"/api/projects/$pid/helpdesk").map(r =>
        assertEquals(r._2.hcursor.get[Boolean]("requesterEdit").toOption, Some(false))
      )
      d0 <- detail(rt, tkey)
      _ = assert(!d0.canEdit)
      off <- edit(rt, tkey, Some(doc("変えた")))
      _ = assertEquals(off._1, Status.Forbidden)
      offTitle <- rename(rt, tkey, "変えた件名")
      _ = assertEquals(offTitle._1, Status.Forbidden)
      // 許す
      _ <- env.put(
        at,
        s"/api/projects/$pid/helpdesk",
        HelpdeskSettingsReq(true, false, Nil, requesterEdit = Some(true)).asJson
      )
      d1 <- detail(rt, tkey)
      _ = assert(d1.canEdit)
      img = Json.obj(
        "type" -> "image".asJson,
        "attrs" -> Json.obj("src" -> "/api/help/attachments/0b7c1d0e-0000-4000-8000-000000000001".asJson)
      )
      body = Json.obj(
        "type" -> "doc".asJson,
        "content" -> Json.arr(
          Json.obj(
            "type" -> "paragraph".asJson,
            "content" -> Json.arr(Json.obj("type" -> "text".asJson, "text" -> "直した本文".asJson))
          ),
          img
        )
      )
      ok <- edit(rt, tkey, Some(body))
      _ = assertEquals(ok._1, Status.NoContent, ok._2.noSpaces)
      d2 <- detail(rt, tkey)
      _ = assert(d2.descriptionHtml.contains("直した本文"), d2.descriptionHtml)
      // 保存したのはタスクの添付の URL（窓口では、表示のときに窓口の URL にする）
      _ = assert(d2.description.exists(_.noSpaces.contains("\"/api/attachments/0b7c1d0e")), d2.description.toString)
      _ = assert(d2.descriptionHtml.contains("/api/help/attachments/0b7c1d0e"), d2.descriptionHtml)
      _ = assertEquals(d2.task.title, "質問")
      prio = env.get(at, s"/api/tasks/$tkey").map(_._2.hcursor.downField("task").get[String]("priority").toOption.get)
      p0 <- prio
      // 件名も同じ設定で変えられる. 件名だけを送れば本文は変わらず、件名・本文のほかの項目は見ない
      named <- patch(rt, tkey, Json.obj("title" -> "直した件名".asJson, "priority" -> "highest".asJson))
      _ = assertEquals(named._1, Status.NoContent, named._2.noSpaces)
      d3 <- detail(rt, tkey)
      _ = assertEquals(d3.task.title, "直した件名")
      p1 <- prio
      _ = assertEquals(p1, p0)
      _ = assertEquals(d3.description, d2.description)
      blank <- rename(rt, tkey, "  ")
      _ = assertEquals(blank._1, Status.BadRequest)
      // エージェントは窓口の API では使わない（タスクの画面で編集する）
      byAgent <- edit(at, tkey, Some(doc("エージェント")))
      _ = assertEquals(byAgent._1, Status.Forbidden)
      titleByAgent <- rename(at, tkey, "エージェント")
      _ = assertEquals(titleByAgent._1, Status.Forbidden)
    } yield ()
  }
}
