package skea.api

import io.circe.syntax.*
import org.http4s.*
import skea.shared.*

import java.util.UUID

/** メンションの候補で上に出す人（担当・コメントした人・報告者、プロジェクトで最近コメントした人）. DB を使う（ApiDbSuite）. */
class MentionNearSpec extends ApiDbSuite {

  withEnv("メンションの候補: タスクの担当・最近コメントした人・報告者の順、タスクが無ければプロジェクトで最近コメントした人") { env =>
    val pkey = "N" + UUID.randomUUID().toString.filter(_.isLetter).toUpperCase.take(6)
    for {
      a <- env.user("近く 一郎")
      (adm, at) = a
      _ <- env.users.update(adm.id, Some(true), None)
      b <- env.user("近く 二郎")
      (ub, bt) = b
      c <- env.user("近く 三郎")
      (uc, _) = c
      p <- env.post(at, "/api/projects", CreateProjectReq(pkey, "近く", None).asJson)
      pid = p._2.hcursor.get[UUID]("id").toOption.get
      _ <- env.put(at, s"/api/projects/$pid/members", SetMemberReq(ub.id, Roles.Edit).asJson)
      _ <- env.put(at, s"/api/projects/$pid/members", SetMemberReq(uc.id, Roles.Edit).asJson)
      t <- env.post(at, s"/api/projects/$pid/tasks", CreateTaskReq("一つ目", assigneeId = Some(uc.id)).asJson)
        .map(_._2.as[TaskDto].toOption.get)
      t2 <- env.post(at, s"/api/projects/$pid/tasks", CreateTaskReq("二つ目").asJson).map(_._2.as[TaskDto].toOption.get)
      _ <- env.post(bt, s"/api/tasks/${t.id}/comments", CommentReq("見ました".asJson).asJson)
      _ <- env.post(at, s"/api/tasks/${t2.id}/comments", CommentReq("こちらも".asJson).asJson)
      near = (q: String) => env.get(at, s"/api/projects/$pid/mention-near$q").map(_._2.as[List[UUID]].toOption.get)
      _ <- near(s"?task=${t.id}").map(n => assertEquals(n, List(uc.id, ub.id, adm.id)))
      _ <- near("").map(n => assertEquals(n, List(adm.id, ub.id)))
      // ほかのプロジェクトのタスクを渡しても、そのタスクの人は出さない
      _ <- near(s"?task=${UUID.randomUUID()}").map(n => assertEquals(n, List(adm.id, ub.id)))
      // 見られない人には返さない
      d <- env.user("よそ 四郎")
      r <- env.get(d._2, s"/api/projects/$pid/mention-near")
      _ = assertEquals(r._1, Status.NotFound)
    } yield ()
  }
}
