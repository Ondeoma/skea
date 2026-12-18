package skea.api

import io.circe.syntax.*
import org.http4s.*
import skea.shared.*

import java.util.UUID

/** プロジェクトをまたぐボード（/api/cross-board）. DB を使う（ApiDbSuite）. */
class CrossBoardSpec extends ApiDbSuite {

  private def keyOf() = "X" + UUID.randomUUID().toString.filter(_.isLetterOrDigit).toUpperCase.take(8)

  withEnv("横断ボード: エージェントは全部、\"ユーザ\"は見える問い合わせだけ. 並べ替えと列の移動はエージェントだけ") { env =>
    def board(token: String) = env.get(token, "/api/cross-board").map(r => r._2.as[CrossBoardDto].toOption.get)
    def mine(b: CrossBoardDto, ps: Set[UUID]) = b.cards.filter(c => ps(c.task.projectId))
    for {
      a <- env.user("横断 一郎")
      (agent, at) = a
      r <- env.user("横断 ユーザ")
      (req1, rt) = r
      pa <- env.projects.create(keyOf(), "開発", "", agent.id).map(_.toOption.get)
      ph <- env.projects.create(keyOf(), "窓口", "", agent.id).map(_.toOption.get)
      _ <- env.put(at, s"/api/projects/$ph/helpdesk", HelpdeskSettingsReq(true, false, Nil).asJson)
      _ <- env.put(at, s"/api/projects/$ph/members", SetMemberReq(req1.id, Roles.Requester).asJson)
      mk = (t: String) =>
        env.post(at, s"/api/projects/$pa/tasks", CreateTaskReq(t, assigneeId = Some(agent.id)).asJson)
          .map(_._2.as[TaskDto].toOption.get)
      t1 <- mk("一つ目")
      t2 <- mk("二つ目")
      t3 <- mk("三つ目")
      h1 <- env.post(rt, s"/api/help/projects/$ph/tasks", HelpRequestReq("質問", None).asJson)
      h1key = h1._2.hcursor.get[String]("key").toOption.get
      _ <- env.post(at, s"/api/projects/$ph/tasks", CreateTaskReq("内部の作業").asJson)
      ps = Set(pa, ph)
      // エージェント: 両方のプロジェクトのタスクが、作業前の列に出る（動かせる）
      ab <- board(at)
      _ = assertEquals(mine(ab, ps).size, 5)
      _ = assert(mine(ab, ps).forall(c => c.agent && c.editable && c.category == StatusCategory.Todo))
      // "ユーザ": 自分の問い合わせだけ（動かせない）
      rb <- board(rt)
      _ = assertEquals(mine(rb, ps).map(_.task.key), List(h1key))
      _ = assert(mine(rb, ps).forall(c => !c.agent && !c.editable))
      // 並べ替え: 三つ目を先頭に
      order = List(t3.id, t1.id, t2.id)
      mv <- env.post(at, "/api/cross-board/move", CrossMoveReq(t3.id, None, order).asJson)
      _ = assertEquals(mv._1, Status.NoContent)
      ab2 <- board(at)
      _ = assertEquals(ab2.cards.map(_.task.id).filter(order.contains), order)
      // 二つ目を一つ目の前へ（前後の値の間に入る）
      _ <- env.post(at, "/api/cross-board/move", CrossMoveReq(t2.id, None, List(t3.id, t2.id, t1.id)).asJson)
      ab3 <- board(at)
      _ = assertEquals(ab3.cards.map(_.task.id).filter(order.contains), List(t3.id, t2.id, t1.id))
      // 列の移動: 一つ目を進行中へ（そのプロジェクトの進行中のステータスになる）
      mv2 <-
        env.post(at, "/api/cross-board/move", CrossMoveReq(t1.id, Some(StatusCategory.InProgress), List(t1.id)).asJson)
      _ = assertEquals(mv2._1, Status.NoContent)
      ab4 <- board(at)
      _ = assertEquals(
        ab4.cards.find(_.task.id == t1.id).map(c => (c.category, c.statusName)),
        Some((StatusCategory.InProgress, "進行中"))
      )
      // 誤った並び・"ユーザ"の移動は断る
      bad <- env.post(at, "/api/cross-board/move", CrossMoveReq(t1.id, None, List(t2.id)).asJson)
      _ = assertEquals(bad._1, Status.BadRequest)
      bad2 <- env.post(at, "/api/cross-board/move", CrossMoveReq(t1.id, Some("nope"), List(t1.id)).asJson)
      _ = assertEquals(bad2._1, Status.BadRequest)
      h1id = mine(rb, ps).head.task.id
      denied <- env.post(rt, "/api/cross-board/move", CrossMoveReq(h1id, Some(StatusCategory.Done), List(h1id)).asJson)
      _ = assert(denied._1 == Status.Forbidden || denied._1 == Status.NotFound, denied.toString)
      rb2 <- board(rt)
      _ = assertEquals(mine(rb2, ps).map(_.category), List(StatusCategory.Todo))
    } yield ()
  }
}
