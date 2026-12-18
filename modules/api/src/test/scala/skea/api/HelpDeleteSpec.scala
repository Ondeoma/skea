package skea.api

import io.circe.syntax.*
import org.http4s.*
import skea.shared.*

import java.util.UUID

/** 窓口で、起票した"ユーザ"が問い合わせを削除する（プロジェクトの設定で許すとき. 既定は許さない）. DB を使う（ApiDbSuite）. */
class HelpDeleteSpec extends ApiDbSuite {

  withEnv("問い合わせの削除: 既定はできない. 設定で許すと起票した本人だけが消せる") { env =>
    def detail(t: String, key: String) = env.get(t, s"/api/help/tasks/$key")
    for {
      a <- env.user("窓口 五郎")
      (agent, at) = a
      r1 <- env.user("問い合わせ 六郎")
      (req1, rt) = r1
      r2 <- env.user("問い合わせ 七郎")
      (req2, ot) = r2
      key = "D" + UUID.randomUUID().toString.filter(_.isLetterOrDigit).toUpperCase.take(8)
      pid <- env.projects.create(key, "問い合わせの削除", "", agent.id).map(_.toOption.get)
      _ <- env.put(at, s"/api/projects/$pid/helpdesk", HelpdeskSettingsReq(true, false, Nil).asJson)
      _ <- env.put(at, s"/api/projects/$pid/members", SetMemberReq(req1.id, Roles.Requester).asJson)
      _ <- env.put(at, s"/api/projects/$pid/members", SetMemberReq(req2.id, Roles.Requester).asJson)
      c <- env.post(rt, s"/api/help/projects/$pid/tasks", HelpRequestReq("消したい質問", None).asJson)
      tkey = c._2.hcursor.get[String]("key").toOption.get
      // 既定はできない
      _ <- env.get(at, s"/api/projects/$pid/helpdesk").map(r =>
        assertEquals(r._2.hcursor.get[Boolean]("requesterDelete").toOption, Some(false))
      )
      d0 <- detail(rt, tkey)
      _ = assert(!d0._2.as[HelpTaskDetailDto].toOption.get.canDelete)
      off <- env.delete(rt, s"/api/help/tasks/$tkey")
      _ = assertEquals(off._1, Status.Forbidden)
      // 許す
      _ <- env.put(
        at,
        s"/api/projects/$pid/helpdesk",
        HelpdeskSettingsReq(true, false, Nil, requesterDelete = Some(true)).asJson
      )
      d1 <- detail(rt, tkey)
      _ = assert(d1._2.as[HelpTaskDetailDto].toOption.get.canDelete)
      // 起票していない"ユーザ"・エージェントは窓口の API では消せない
      other <- env.delete(ot, s"/api/help/tasks/$tkey")
      _ = assert(other._1 == Status.Forbidden || other._1 == Status.NotFound, other._1.toString)
      byAgent <- env.delete(at, s"/api/help/tasks/$tkey")
      _ = assertEquals(byAgent._1, Status.Forbidden)
      ok <- env.delete(rt, s"/api/help/tasks/$tkey")
      _ = assertEquals(ok._1, Status.NoContent, ok._2.noSpaces)
      gone <- detail(rt, tkey)
      _ = assertEquals(gone._1, Status.NotFound)
    } yield ()
  }
}
