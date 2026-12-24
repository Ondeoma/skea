package skea.api

import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import skea.shared.*

import java.util.UUID

/** タスクを別のプロジェクトへ移す（/api/tasks/{id}/transfer）. DB を使う（ApiDbSuite）. */
class TransferSpec extends ApiDbSuite {

  private def keyOf() = "T" + UUID.randomUUID().toString.filter(_.isLetterOrDigit).toUpperCase.take(8)
  private def task(r: (Status, Json)): TaskDto = r._2.as[TaskDto].fold(e => fail(s"$r: $e"), identity)

  withEnv("移すと、サブタスク・コメント・ラベル・フィールドが付いてきて、前のキーでも開け、戻すと前のキーに戻る") { env =>
    val (ka, kb) = (keyOf(), keyOf())
    for {
      a <- env.user("移動 一郎")
      (me, tk) = a
      o <- env.user("移動 二郎")
      (other, otk) = o
      pa <- env.projects.create(ka, "元", "", me.id).map(_.toOption.get)
      pb <- env.projects.create(kb, "先", "", me.id).map(_.toOption.get)
      _ <- env.put(tk, s"/api/projects/$pa/members", SetMemberReq(other.id, Roles.Edit).asJson)
      la <- env.projects.ensureLabel(pa, "緊急", Some("#dc2626"))
      lb <- env.projects.ensureLabel(pa, "共通", None)
      lbDest <- env.projects.ensureLabel(pb, "共通", None)
      field = (pid: UUID, name: String, kind: String, opts: List[String]) =>
        env.post(
          tk,
          s"/api/projects/$pid/fields",
          Json.obj("name" -> name.asJson, "kind" -> kind.asJson, "options" -> opts.asJson, "required" -> false.asJson)
        ).map(r => r._2.hcursor.get[String]("id").fold(e => fail(s"$r: $e"), identity))
      f1 <- field(pa, "客先", "text", Nil)
      f2 <- field(pa, "規模", "select", List("大", "小"))
      f3 <- field(pa, "だけ", "text", Nil)
      g1 <- field(pb, "客先", "text", Nil)
      _ <- field(pb, "規模", "select", List("中"))
      st <- env.projects.statuses(pa)
      doing = st.find(_.category == StatusCategory.InProgress).get
      done = st.find(_.category == StatusCategory.Done).get
      outer <- env.post(tk, s"/api/projects/$pa/tasks", CreateTaskReq("親").asJson).map(task)
      t <- env.post(
        tk,
        s"/api/projects/$pa/tasks",
        CreateTaskReq(
          "移すもの",
          statusId = Some(doing.id),
          parentId = Some(outer.id),
          assigneeId = Some(other.id),
          labelIds = List(la.id, lb.id),
          fields = Map(f1 -> "A社".asJson, f2 -> "大".asJson, f3 -> "x".asJson)
        ).asJson
      ).map(task)
      sub <- env.post(
        tk,
        s"/api/projects/$pa/tasks",
        CreateTaskReq("子", statusId = Some(done.id), parentId = Some(t.id), assigneeId = Some(me.id)).asJson
      ).map(task)
      _ <- env.post(tk, s"/api/tasks/${t.id}/comments", Json.obj("body" -> "こんにちは".asJson))
      _ <- env.post(tk, s"/api/tasks/${t.id}/dependencies", CreateDependencyReq(outer.key, None).asJson)
      // 移す前の確認
      pv <- env.get(tk, s"/api/tasks/${t.key}/transfer?projectId=$pb").map(_._2.as[TransferPreviewDto].toOption.get)
      _ = assertEquals(
        (pv.subtasks, pv.newLabels, pv.lostFields.sorted, pv.lostAssignees, pv.parent, pv.dependencies),
        (1, List("緊急"), List("だけ", "規模"), List("移動 二郎"), true, 1)
      )
      // 移す先を編集できない人・同じプロジェクト・古い版・よそのステータスは断る
      denied <- env.post(otk, s"/api/tasks/${t.id}/transfer", TransferTaskReq(pb).asJson)
      _ = assertEquals(denied._1, Status.NotFound)
      same <- env.post(tk, s"/api/tasks/${t.id}/transfer", TransferTaskReq(pa).asJson)
      _ = assertEquals(same._1, Status.BadRequest)
      old <- env.post(tk, s"/api/tasks/${t.id}/transfer", TransferTaskReq(pb, None, Some(99)).asJson)
      _ = assertEquals(old._1, Status.Conflict)
      badSt <- env.post(tk, s"/api/tasks/${t.id}/transfer", TransferTaskReq(pb, Some(doing.id)).asJson)
      _ = assertEquals(badSt._1, Status.BadRequest)
      // 移す
      m <- env.post(tk, s"/api/tasks/${t.id}/transfer", TransferTaskReq(pb).asJson).map(task)
      stB <- env.projects.statuses(pb)
      _ = assertEquals((m.id, m.key, m.projectId, m.parentId, m.assignee), (t.id, s"$kb-1", pb, None, None))
      _ = assertEquals(stB.find(_.id == m.statusId).map(_.name), Some(doing.name))
      _ = assertEquals((m.commentCount, m.labelIds.size, m.labelIds.contains(lbDest.id)), (1, 2, true))
      d <- env.get(tk, s"/api/tasks/${t.key}").map(_._2.as[TaskDetailDto].fold(e => fail(e.toString), identity))
      _ = assertEquals((d.task.key, d.fields, d.predecessors), (m.key, Map(g1 -> "A社".asJson), Nil))
      _ = assertEquals(
        d.subtasks.map(x => (x.id, x.key, x.assignee.map(_.id), x.resolvedAt.isDefined)),
        List((sub.id, s"$kb-2", Some(me.id), true))
      )
      // 前のキーでの引き当て（検索の key:・まとめて読む・コミットのリンク）と、元のプロジェクトの一覧
      look <- env.tasks.lookup(List(t.key, m.key))
      _ = assertEquals(look.map((p, r) => (p, r.key, r.currentKey)).toSet, Set((pb, t.key, m.key), (pb, m.key, m.key)))
      byKey <- env.tasks.idsByKeys(Some(pa), List(t.key, outer.key))
      _ = assertEquals(byKey, Map(t.key -> t.id, outer.key -> outer.id))
      hits <- env.get(tk, s"/api/search?q=key:${t.key}")
      _ = assertEquals(hits._2.hcursor.get[Int]("total"), Right(1))
      left <- env.tasks.backlog(pa)
      _ = assertEquals(left.map(_.id), List(outer.id))
      // 履歴: 移した先はタスクの分だけ、元のプロジェクトは前のキーだけ. 移す先を見られない人には、もう見えない
      h <- env.tasks.history(t.id, 50)
      ev = h.find(_.kind == EventKind.TaskTransferred).get
      _ = assertEquals(ev.detail.hcursor.downField("lost").as[List[Json]].map(_.size), Right(2))
      acts <- env.tasks.activity(pa, None, 50)
      _ = assert(acts.exists(e => e.kind == EventKind.TaskTransferred && e.taskId.isEmpty))
      _ = assert(!acts.exists(_.detail.noSpaces.contains(m.key)), acts.toString)
      gone <- env.get(otk, s"/api/tasks/${t.key}")
      _ = assertEquals(gone._1, Status.NotFound)
      // 元に戻すと、前のキー（サブタスクも）. その後の新しいタスクの番号はずれない
      b <- env.post(tk, s"/api/tasks/${m.key}/transfer", TransferTaskReq(pa).asJson).map(task)
      _ = assertEquals(b.key, t.key)
      sb <- env.tasks.core(sub.id)
      _ = assertEquals(sb.map(_.key), Some(sub.key))
      viaB <- env.tasks.coreByKey(m.key)
      _ = assertEquals(viaB.map(_.id), Some(t.id))
      n <- env.post(tk, s"/api/projects/$pa/tasks", CreateTaskReq("次").asJson).map(task)
      _ = assertEquals(n.key, s"$ka-4")
    } yield ()
  }

  // 画面（TaskView）は、タスクの API が 404 のとき、窓口の API で見られれば窓口の画面へ移す
  withEnv("タスクの画面で見られない\"ユーザ\"は、窓口の API でなら前のキーでも見られる. 見られない人には、無いタスクと同じ答えを返す") { env =>
    for {
      a <- env.user("切替 一郎")
      (me, tk) = a
      r <- env.user("切替 ユーザ")
      (rq, rt) = r
      o <- env.user("切替 ほかの人")
      (other, ot) = o
      ps <- List("窓口A", "窓口B").traverse(n => env.projects.create(keyOf(), n, "", me.id).map(_.toOption.get))
      _ <- ps.traverse_(p => env.put(tk, s"/api/projects/$p/helpdesk", HelpdeskSettingsReq(true, false, Nil).asJson))
      _ <- ps.traverse_(p =>
        List(rq, other).traverse_(u =>
          env.put(tk, s"/api/projects/$p/members", SetMemberReq(u.id, Roles.Requester).asJson)
        )
      )
      // ほかのプロジェクトではエージェント（窓口だけの人ではない）
      dev <- env.projects.create(keyOf(), "開発", "", me.id).map(_.toOption.get)
      _ <- env.put(tk, s"/api/projects/$dev/members", SetMemberReq(rq.id, Roles.Edit).asJson)
      h <- env.post(rt, s"/api/help/projects/${ps.head}/tasks", HelpRequestReq("質問", None).asJson)
      key = h._2.hcursor.get[String]("key").toOption.get
      m <- env.post(tk, s"/api/tasks/$key/transfer", TransferTaskReq(ps(1)).asJson).map(task)
      _ <- List(key, m.key).traverse_(k =>
        for {
          t <- env.get(rt, s"/api/tasks/$k")
          _ = assertEquals(t._1, Status.NotFound)
          v <- env.get(rt, s"/api/help/tasks/$k")
          _ = assertEquals(v._2.hcursor.downField("task").get[String]("key"), Right(m.key))
          t2 <- env.get(ot, s"/api/tasks/$k")
          v2 <- env.get(ot, s"/api/help/tasks/$k")
          none <- env.get(ot, s"/api/tasks/${keyOf()}-1")
          none2 <- env.get(ot, s"/api/help/tasks/${keyOf()}-1")
          _ = assertEquals((t2, v2), (none, none2))
          _ = assertEquals((t2._1, v2._1), (Status.NotFound, Status.NotFound))
          // エージェントは、今までどおりタスクの API で見られる
          ag <- env.get(tk, s"/api/tasks/$k")
          _ = assertEquals(ag._1, Status.Ok)
        } yield ()
      )
    } yield ()
  }

  withEnv("窓口から、ふつうのプロジェクトへ移すと、共有と問い合わせの印が外れる. 窓口へ移すと自動のスプリントに入る") { env =>
    for {
      a <- env.user("窓口 一郎")
      (me, tk) = a
      r <- env.user("窓口 ユーザ")
      (rq, rt) = r
      ph <- env.projects.create(keyOf(), "窓口", "", me.id).map(_.toOption.get)
      pd <- env.projects.create(keyOf(), "開発", "", me.id).map(_.toOption.get)
      _ <- env.put(tk, s"/api/projects/$ph/helpdesk", HelpdeskSettingsReq(true, false, Nil).asJson)
      _ <- env.put(tk, s"/api/projects/$ph/members", SetMemberReq(rq.id, Roles.Requester).asJson)
      h <- env.post(rt, s"/api/help/projects/$ph/tasks", HelpRequestReq("質問", None).asJson)
      key = h._2.hcursor.get[String]("key").toOption.get
      before <- env.get(rt, s"/api/help/tasks/$key")
      _ = assertEquals(before._1, Status.Ok)
      m <- env.post(tk, s"/api/tasks/$key/transfer", TransferTaskReq(pd).asJson).map(task)
      _ = assertEquals((m.inquiry, m.sprintId, m.reporter.map(_.id)), (false, None, Some(rq.id)))
      after <- env.get(rt, s"/api/help/tasks/$key")
      _ = assertEquals(after._1, Status.NotFound)
      b <- env.post(tk, s"/api/tasks/${m.id}/transfer", TransferTaskReq(ph).asJson).map(task)
      _ = assert(b.sprintId.isDefined)
      _ = assertEquals(b.key, key)
      _ <- env.projects.update(pd, UpdateProjectReq(None, None, None, Some(true)))
      arch <- env.post(tk, s"/api/tasks/${m.id}/transfer", TransferTaskReq(pd).asJson)
      _ = assertEquals(arch._1, Status.BadRequest)
    } yield ()
  }

  withEnv("ふつうのプロジェクトから窓口へ移すと、コメント・添付はすべて内部になり、1 つずつ公開にできる") { env =>
    def attach(task: UUID, by: UUID, name: String) =
      env.tasks.addAttachment(task, s"t/$name", name, 3, "text/plain", "x", by)
    def comment(tk: String, task: UUID, body: String) =
      env.post(tk, s"/api/tasks/$task/comments", Json.obj("body" -> body.asJson))
        .map(r => r._2.as[CommentDto].fold(e => fail(s"$r: $e"), identity))
    for {
      a <- env.user("非公開 一郎")
      (me, tk) = a
      r <- env.user("非公開 ユーザ")
      (rq, rt) = r
      dev <- env.projects.create(keyOf(), "開発", "", me.id).map(_.toOption.get)
      hs <- List("窓口A", "窓口B").traverse(n => env.projects.create(keyOf(), n, "", me.id).map(_.toOption.get))
      _ <- hs.traverse_(p =>
        env.put(tk, s"/api/projects/$p/helpdesk", HelpdeskSettingsReq(true, false, Nil).asJson) *>
          env.put(tk, s"/api/projects/$p/members", SetMemberReq(rq.id, Roles.Requester).asJson)
      )
      _ <- env.put(tk, s"/api/projects/$dev/members", SetMemberReq(rq.id, Roles.Edit).asJson)
      // 報告者が、移す先では"ユーザ"になる人
      t <- env.post(rt, s"/api/projects/$dev/tasks", CreateTaskReq("相談").asJson).map(task)
      sub <- env.post(tk, s"/api/projects/$dev/tasks", CreateTaskReq("子", parentId = Some(t.id)).asJson).map(task)
      f1 <- attach(t.id, me.id, "a.txt")
      f2 <- attach(t.id, me.id, "b.txt")
      c1 <- comment(tk, t.id, s"社内の話 [a](/api/attachments/$f1)")
      _ <- comment(tk, t.id, "もう 1 件")
      _ <- comment(tk, sub.id, "子の話")
      pv <-
        env.get(tk, s"/api/tasks/${t.id}/transfer?projectId=${hs.head}").map(_._2.as[TransferPreviewDto].toOption.get)
      _ = assertEquals(pv.hidden, 5)
      m <- env.post(tk, s"/api/tasks/${t.id}/transfer", TransferTaskReq(hs.head).asJson).map(task)
      help = (k: String) =>
        env.get(rt, s"/api/help/tasks/$k").map { x =>
          val c = x._2.hcursor
          assertEquals(x._1, Status.Ok)
          (
            c.downField("comments").values.toList.flatten.flatMap(_.hcursor.get[UUID]("id").toOption),
            c.downField("attachments").values.toList.flatten.flatMap(_.hcursor.get[UUID]("id").toOption)
          )
        }
      _ <- help(m.key).map(assertEquals(_, (Nil, Nil)))
      subs <- env.tasks.comments(sub.id)
      _ = assertEquals(subs.map(_.internal), List(true))
      // "ユーザ"は切り替えられない. エージェントが公開にすると、貼った添付も一緒に見える
      no <- env.put(rt, s"/api/comments/${c1.id}/internal", InternalReq(false).asJson)
      _ = assertEquals(no._1, Status.NotFound)
      no2 <- env.put(rt, s"/api/attachments/$f2/internal", InternalReq(false).asJson)
      _ = assertEquals(no2._1, Status.NotFound)
      _ <- env.put(tk, s"/api/comments/${c1.id}/internal", InternalReq(false).asJson).map(x =>
        assertEquals(x._1, Status.Ok)
      )
      _ <- help(m.key).map(assertEquals(_, (List(c1.id), List(f1))))
      _ <- env.put(tk, s"/api/attachments/$f2/internal", InternalReq(false).asJson)
      _ <- help(m.key).map(x => assertEquals((x._1, x._2.toSet), (List(c1.id), Set(f1, f2))))
      // 窓口どうしの移動では、もう見えていたものはそのまま
      pv2 <-
        env.get(tk, s"/api/tasks/${t.id}/transfer?projectId=${hs(1)}").map(_._2.as[TransferPreviewDto].toOption.get)
      _ = assertEquals(pv2.hidden, 0)
      m2 <- env.post(tk, s"/api/tasks/${t.id}/transfer", TransferTaskReq(hs(1)).asJson).map(task)
      _ <- help(m2.key).map(x => assertEquals((x._1, x._2.toSet), (List(c1.id), Set(f1, f2))))
      // 内部に戻すと、そのコメントだけに貼った添付も隠れる
      _ <- env.put(tk, s"/api/comments/${c1.id}/internal", InternalReq(true).asJson)
      _ <- help(m2.key).map(assertEquals(_, (Nil, List(f2))))
    } yield ()
  }
}
