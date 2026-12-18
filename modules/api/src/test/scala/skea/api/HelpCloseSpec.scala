package skea.api

import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import skea.shared.*

import java.util.UUID

/** 窓口で、起票した"ユーザ"が問い合わせを完了にする・再開する（プロジェクトの設定で許すとき）. DB を使う（ApiDbSuite）. */
class HelpCloseSpec extends ApiDbSuite {

  withEnv("起票した本人は完了・再開でき、設定で止めればできない. エージェント・本人でない人は使えない") { env =>
    def detail(t: String, key: String) =
      env.get(t, s"/api/help/tasks/$key").map(_._2.as[HelpTaskDetailDto].toOption.get)
    for {
      a <- env.user("窓口 一郎")
      (agent, at) = a
      r1 <- env.user("問い合わせ 花子")
      (req1, rt) = r1
      r2 <- env.user("問い合わせ 次郎")
      (req2, rt2) = r2
      key = "C" + UUID.randomUUID().toString.filter(_.isLetterOrDigit).toUpperCase.take(8)
      pid <- env.projects.create(key, "完了の確認", "", agent.id).map(_.toOption.get)
      _ <- env.put(at, s"/api/projects/$pid/helpdesk", HelpdeskSettingsReq(true, false, Nil).asJson)
      _ <- env.put(at, s"/api/projects/$pid/members", SetMemberReq(req1.id, Roles.Requester).asJson)
      _ <- env.put(at, s"/api/projects/$pid/members", SetMemberReq(req2.id, Roles.Requester).asJson)
      c <- env.post(rt, s"/api/help/projects/$pid/tasks", HelpRequestReq("質問", None).asJson)
      tkey = c._2.hcursor.get[String]("key").toOption.get
      // 既定はできる
      d0 <- detail(rt, tkey)
      _ = assert(d0.canClose)
      close <- env.post(rt, s"/api/help/tasks/$tkey/close", Json.obj())
      _ = assertEquals(close._1, Status.NoContent)
      d1 <- detail(rt, tkey)
      _ = assertEquals(d1.task.statusCategory, StatusCategory.Done)
      reopen <- env.post(rt, s"/api/help/tasks/$tkey/reopen", Json.obj())
      _ = assertEquals(reopen._1, Status.NoContent)
      d2 <- detail(rt, tkey)
      _ = assertEquals(d2.task.statusCategory, StatusCategory.Todo)
      // 本人でない"ユーザ"（見えない）・エージェント（窓口の API では使わない）
      other <- env.post(rt2, s"/api/help/tasks/$tkey/close", Json.obj())
      _ = assertEquals(other._1, Status.NotFound)
      byAgent <- env.post(at, s"/api/help/tasks/$tkey/close", Json.obj())
      _ = assertEquals(byAgent._1, Status.Forbidden)
      _ <- detail(at, tkey).map(d => assert(!d.canClose))
      // 設定で止める
      _ <- env.put(
        at,
        s"/api/projects/$pid/helpdesk",
        HelpdeskSettingsReq(true, false, Nil, requesterClose = Some(false)).asJson
      )
      _ <- env.get(at, s"/api/projects/$pid/helpdesk").map(r =>
        assertEquals(r._2.hcursor.get[Boolean]("requesterClose").toOption, Some(false))
      )
      d3 <- detail(rt, tkey)
      _ = assert(!d3.canClose)
      off <- env.post(rt, s"/api/help/tasks/$tkey/close", Json.obj())
      _ = assertEquals(off._1, Status.Forbidden)
    } yield ()
  }
}
