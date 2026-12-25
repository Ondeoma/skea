package skea.api

import cats.syntax.all.*
import io.circe.syntax.*
import org.http4s.*
import skea.shared.*

/** 窓口の問い合わせの画面に出す、ウォッチしているエージェントの一覧（プロジェクトの設定）. DB を使う（ApiDbSuite）. */
class HelpWatchersSpec extends ApiDbSuite {

  withEnv("ウォッチしているエージェントは、設定で許したときだけ窓口に出し、\"ユーザ\"のウォッチャーは出さない") { env =>
    for {
      o <- env.user("持ち主 花子")
      (owner, ot) = o
      a <- env.user("担当 三郎")
      (agent, at) = a
      r <- env.user("問い合わせ 四郎")
      (req, rt) = r
      pid <- env.projects.create(TestKeys.project("W"), "ウォッチャー", "", owner.id).map(_.toOption.get)
      settings = HelpdeskSettingsReq(true, false, Nil)
      set = (s: HelpdeskSettingsReq) => env.put(ot, s"/api/projects/$pid/helpdesk", s.asJson)
      _ <- set(settings)
      _ <- env.put(ot, s"/api/projects/$pid/members", SetMemberReq(agent.id, "edit").asJson)
      _ <- env.put(ot, s"/api/projects/$pid/members", SetMemberReq(req.id, Roles.Requester).asJson)
      c <- env.post(rt, s"/api/help/projects/$pid/tasks", HelpRequestReq("質問", None).asJson)
      help = s"/api/help/tasks/${c._2.hcursor.get[String]("key").toOption.get}"
      watchers =
        (t: String) => env.get(t, help).map(_._2.as[HelpTaskDetailDto].toOption.get.watchers.map(_.map(_.id).toSet))
      _ <- List(rt, at).traverse_(t =>
        env.post(t, s"$help/watch", ().asJson).map(x => assert(x._1.isSuccess, x._2.noSpaces))
      )

      // 既定では、だれにも出さない
      _ <- watchers(rt).map(assertEquals(_, None))
      _ <- watchers(at).map(assertEquals(_, None))

      _ <- set(settings.copy(showWatchers = Some(true))).map(x => assert(x._1.isSuccess, x._2.noSpaces))
      shown <- watchers(rt)
      _ = assert(shown.exists(_.contains(agent.id)), shown)
      _ = assert(!shown.exists(_.contains(req.id)), shown)
      _ <- watchers(at).map(assertEquals(_, shown))

      // 項目を送らなければ設定は変わらない. ウォッチをやめた人は消える
      _ <- set(settings)
      _ <- env.call(at, Method.DELETE, s"$help/watch", None)
      left <- watchers(rt)
      _ = assert(left.exists(!_.contains(agent.id)), left)
    } yield ()
  }
}
