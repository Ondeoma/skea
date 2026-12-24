package skea.api

import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import skea.core.*
import skea.shared.*

import java.util.UUID

/**
 * ヘルプデスクの API: "ユーザ"（requester）に、内部コメント・共有されていないタスク・エージェント向けの API が見えないこと。
 * DB を使う（ApiDbSuite）。
 */
class HelpdeskApiSpec extends ApiDbSuite {

  private def doc(text: String): Json = RichText.fromPlain(text)

  private def keys(j: Json): Set[String] = j.asArray.toList.flatten.flatMap(_.hcursor.get[String]("key").toOption).toSet

  withEnv("\"ユーザ\"には内部コメント・共有されていないタスク・エージェント向けの API が見えない") { env =>
    for {
      a <- env.user("エージェント")
      (agent, at) = a
      r <- env.user("ユーザ 一郎")
      (req1, rt) = r
      o <- env.user("ユーザ 二郎")
      (req2, ot) = o
      key = "H" + UUID.randomUUID().toString.filter(_.isLetterOrDigit).toUpperCase.take(8)
      pid <- env.projects.create(key, "ヘルプデスク", "", agent.id).map(_.toOption.get)
      // ヘルプデスクを有効にする前は"ユーザ"を付けられない
      bad <- env.put(at, s"/api/projects/$pid/members", SetMemberReq(req1.id, Roles.Requester).asJson)
      _ = assertEquals(bad._1, Status.BadRequest)
      _ <- env.put(at, s"/api/projects/$pid/helpdesk", HelpdeskSettingsReq(true, true, Nil).asJson).map(r =>
        assertEquals(r._1, Status.NoContent)
      )
      _ <- env.put(at, s"/api/projects/$pid/members", SetMemberReq(req1.id, Roles.Requester).asJson).map(r =>
        assertEquals(r._1, Status.NoContent)
      )
      // req2 は窓口からゲスト登録する
      joined <- env.post(ot, s"/api/help/portal/$key/join", Json.obj())
      _ = assertEquals((joined._1, joined._2.hcursor.get[String]("role").toOption), (Status.Ok, Some(Roles.Requester)))
      // 問い合わせ（req1）と、共有していないエージェントのタスク
      created <-
        env.post(rt, s"/api/help/projects/$pid/tasks", HelpRequestReq("ログインできません", Some(doc("パスワードを忘れました"))).asJson)
      _ = assertEquals(created._1, Status.Created)
      reqKey = created._2.hcursor.get[String]("key").toOption.get
      inner <- env.post(at, s"/api/projects/$pid/tasks", CreateTaskReq("社内の作業").asJson)
      innerKey = inner._2.hcursor.get[String]("key").toOption.get
      // エージェントの内部コメントと公開の回答
      _ <- env.post(at, s"/api/tasks/$reqKey/comments", CommentReq(doc("社外秘のメモ"), Some(true)).asJson).map(r =>
        assertEquals(r._1, Status.Created)
      )
      _ <- env.post(at, s"/api/tasks/$reqKey/comments", CommentReq(doc("リセットしました")).asJson).map(r =>
        assertEquals(r._1, Status.Created)
      )

      // ---- "ユーザ"の窓口
      list <- env.get(rt, s"/api/help/projects/$pid/tasks")
      _ = assertEquals(keys(list._2), Set(reqKey))
      det <- env.get(rt, s"/api/help/tasks/$reqKey")
      _ = assertEquals(det._1, Status.Ok)
      texts = det._2.hcursor.downField("comments").as[List[CommentDto]].toOption.get.map(_.html)
      _ = assert(texts.exists(_.contains("リセットしました")) && !texts.exists(_.contains("社外秘")), texts)
      _ = assert(!det._2.noSpaces.contains("社外秘"))
      _ <- env.get(rt, s"/api/help/tasks/$innerKey").map(r => assertEquals(r._1, Status.NotFound, "共有されていないタスク"))
      _ <- env.get(ot, s"/api/help/tasks/$reqKey").map(r => assertEquals(r._1, Status.NotFound, "ほかの\"ユーザ\"の問い合わせ"))
      // 返信の内部フラグは無視される（"ユーザ"は内部コメントを書けない）
      rep <- env.post(rt, s"/api/help/tasks/$reqKey/comments", CommentReq(doc("ありがとう"), Some(true)).asJson)
      _ = assertEquals(rep._2.hcursor.get[Boolean]("internal").toOption, Some(false))

      // ---- 窓口の検索: 自分に見えるものの公開の部分だけで探す（内部コメント・共有されていないタスクの語では当たらない）
      search = (t: String, q: String) =>
        env.get(t, s"/api/help/projects/$pid/search?q=${java.net.URLEncoder.encode(q, "UTF-8")}")
      hits = (j: Json) => j.hcursor.downField("hits").as[List[HelpHitDto]].toOption.getOrElse(Nil).map(_.task.key).toSet
      _ <- search(rt, "リセット").map(r => assertEquals(hits(r._2), Set(reqKey), "公開の回答の語で当たる"))
      _ <- search(rt, "パスワード").map(r => assertEquals(hits(r._2), Set(reqKey), "説明の語で当たる"))
      _ <- search(rt, "社外秘").map(r => assertEquals(hits(r._2), Set.empty[String], "内部コメントの語では当たらない"))
      _ <- search(rt, "社外比").map(r => assertEquals(hits(r._2), Set.empty[String], "タイプミスを許す一致でも内部コメントには当たらない"))
      _ <- search(rt, "comment:社外秘").map(r => assertEquals(hits(r._2), Set.empty[String]))
      _ <- search(rt, "社内").map(r => assertEquals(hits(r._2), Set.empty[String], "共有されていないタスクは当たらない"))
      _ <- search(rt, s"key:$innerKey").map(r => assertEquals(hits(r._2), Set.empty[String]))
      _ <- search(rt, "is:mine has:comments order:-created").map(r => assertEquals(hits(r._2), Set(reqKey)))
      _ <- search(rt, "-リセット").map(r => assertEquals(hits(r._2), Set.empty[String], "除外の語は公開の回答も見る"))
      lab <- search(rt, "label:バグ")
      _ = assert(lab._2.hcursor.get[String]("error").toOption.exists(_.contains("label")), lab)
      ord <- search(rt, "order:priority")
      _ = assert(ord._2.hcursor.get[String]("error").isRight, ord)
      _ <- search(ot, "ログイン").map(r => assertEquals(hits(r._2), Set.empty[String], "ほかの\"ユーザ\"の問い合わせは当たらない"))

      // ---- エージェント向けの API は使えない（存在も知らせない）
      agentApis = List(
        s"/api/tasks/$reqKey",
        s"/api/tasks/$reqKey/comments",
        s"/api/tasks/$reqKey/history",
        s"/api/tasks/$reqKey/shares",
        s"/api/tasks/$innerKey",
        s"/api/projects/$pid",
        s"/api/projects/$pid/meta",
        s"/api/projects/$pid/board",
        s"/api/projects/$pid/backlog",
        s"/api/projects/$pid/changes?since=0",
        s"/api/projects/$pid/activity",
        s"/api/projects/$pid/members",
        s"/api/projects/$pid/helpdesk",
        s"/api/projects/by-key/$key"
      )
      codes <- agentApis.traverse(p => env.get(rt, p).map(p -> _._1))
      _ = assertEquals(codes.filter(_._2 != Status.NotFound), Nil)
      plist <- env.get(rt, "/api/projects")
      _ = assert(!plist._2.noSpaces.contains(pid.toString), "プロジェクトの一覧に出さない")
      found <- env.get(rt, s"/api/search?q=${java.net.URLEncoder.encode("社内", "UTF-8")}")
      _ = assertEquals(found._2.hcursor.downField("items").focus.flatMap(_.asArray).map(_.size).getOrElse(0), 0)
      _ <- env.post(rt, s"/api/projects/$pid/tasks", CreateTaskReq("勝手に作る").asJson).map(r =>
        assertEquals(r._1, Status.NotFound)
      )
      _ <- env.post(rt, s"/api/tasks/$reqKey/comments", CommentReq(doc("直接")).asJson).map(r =>
        assertEquals(r._1, Status.NotFound)
      )

      // ---- エージェントは内部コメントも見え、共有すると"ユーザ"に見える
      all <- env.get(at, s"/api/tasks/$reqKey/comments")
      _ = assert(all._2.noSpaces.contains("社外秘"))
      shared <- env.put(at, s"/api/tasks/$innerKey/shares", TaskSharesReq(Nil, List(req2.id), notifyNew = true).asJson)
      _ = assertEquals(shared._1, Status.Ok)
      _ <- env.get(ot, s"/api/help/tasks/$innerKey").map(r => assertEquals(r._1, Status.Ok))
      _ <- env.get(ot, s"/api/help/projects/$pid/tasks").map(r => assertEquals(keys(r._2), Set(innerKey)))
      _ <- search(ot, "is:shared 社内").map(r => assertEquals(hits(r._2), Set(innerKey), "共有されると検索でも見つかる"))

      // ---- 通知: req1 には公開の回答だけ（内部コメントは届かない）、リンクは窓口の画面
      n1 <- env.activity.list(req1.id, Nil, unreadOnly = false, List(pid), None, 50)
      _ = assert(n1.items.nonEmpty && n1.items.forall(n => !n.body.contains("社外秘")), n1.items)
      _ = assert(n1.items.exists(_.kind == NotificationKind.Comment))
      n2 <- env.activity.list(req2.id, Nil, unreadOnly = false, List(pid), None, 50)
      _ = assertEquals(n2.items.map(_.kind), List(NotificationKind.Shared))
      na <- env.activity.list(agent.id, Nil, unreadOnly = false, List(pid), None, 50)
      _ = assert(na.items.exists(_.kind == NotificationKind.Request), "新しい問い合わせはエージェントに届く")
    } yield ()
  }

  withEnv("窓口の問い合わせの担当者はプロジェクトのリーダーになり、リーダーを担当者にできなければ空にする") { env =>
    def assignee(r: (Status, Json)) = r._2.as[TaskDetailDto].toOption.flatMap(_.task.assignee.map(_.id))
    for {
      a <- env.user("リーダー 一郎")
      (lead, at) = a
      b <- env.user("リーダー 二郎")
      (lead2, _) = b
      r <- env.user("ユーザ 三郎")
      (req1, rt) = r
      key = "L" + UUID.randomUUID().toString.filter(_.isLetterOrDigit).toUpperCase.take(8)
      pid <- env.projects.create(key, "リーダーに割り当て", "", lead.id).map(_.toOption.get)
      _ <- env.put(at, s"/api/projects/$pid/helpdesk", HelpdeskSettingsReq(true, true, Nil).asJson)
      _ <- env.put(at, s"/api/projects/$pid/members", SetMemberReq(req1.id, Roles.Requester).asJson)
      _ <- env.put(at, s"/api/projects/$pid/members", SetMemberReq(lead2.id, Roles.Edit).asJson)
      // 作った人（lead）がリーダー
      c1 <- env.post(rt, s"/api/help/projects/$pid/tasks", HelpRequestReq("質問 1", None).asJson)
      _ = assertEquals(c1._1, Status.Created)
      t1 <- env.get(at, s"/api/tasks/${c1._2.hcursor.get[String]("key").toOption.get}")
      _ = assertEquals(assignee(t1), Some(lead.id))
      // リーダーを替えて、その人を無効にすると、担当者は空で作る（問い合わせは失敗させない）
      _ <- env.call(
        at,
        Method.PATCH,
        s"/api/projects/$pid",
        Some(UpdateProjectReq(None, None, Some(lead2.id), None).asJson)
      )
      _ <- env.users.update(lead2.id, None, Some(true))
      c2 <- env.post(rt, s"/api/help/projects/$pid/tasks", HelpRequestReq("質問 2", None).asJson)
      _ = assertEquals(c2._1, Status.Created)
      t2 <- env.get(at, s"/api/tasks/${c2._2.hcursor.get[String]("key").toOption.get}")
      _ = assertEquals(assignee(t2), None)
    } yield ()
  }

  withEnv("ゲスト登録: 許可していない窓口・ドメインの違う人は参加できない") { env =>
    for {
      a <- env.user("エージェント")
      (agent, at) = a
      g <- env.user("ゲスト")
      (_, gt) = g
      key = "G" + UUID.randomUUID().toString.filter(_.isLetterOrDigit).toUpperCase.take(8)
      pid <- env.projects.create(key, "窓口", "", agent.id).map(_.toOption.get)
      _ <- env.post(gt, s"/api/help/portal/$key/join", Json.obj()).map(r =>
        assertEquals(r._1, Status.NotFound, "ヘルプデスクでない")
      )
      _ <- env.put(at, s"/api/projects/$pid/helpdesk", HelpdeskSettingsReq(true, false, Nil).asJson)
      _ <-
        env.get(gt, s"/api/help/portal/$key").map(r => assertEquals(r._1, Status.NotFound, "ゲスト登録を許可していない窓口は名前も出さない"))
      _ <- env.put(at, s"/api/projects/$pid/helpdesk", HelpdeskSettingsReq(true, true, List("corp.example.jp")).asJson)
      _ <- env.post(gt, s"/api/help/portal/$key/join", Json.obj()).map(r =>
        assertEquals(r._1, Status.Forbidden, "ドメインが違う")
      )
      _ <- env.put(at, s"/api/projects/$pid/helpdesk", HelpdeskSettingsReq(true, true, List("example.com")).asJson)
      _ <- env.post(gt, s"/api/help/portal/$key/join", Json.obj()).map(r => assertEquals(r._1, Status.Ok))
      _ <- env.get(gt, s"/api/help/projects").map(r => assert(r._2.noSpaces.contains(key)))
      // 管理者の設定は"ユーザ"には使えない
      _ <- env.put(gt, s"/api/projects/$pid/helpdesk", HelpdeskSettingsReq(true, true, Nil).asJson).map(r =>
        assertEquals(r._1, Status.NotFound)
      )
    } yield ()
  }

  withEnv("ヘルプデスク: すべてのタスクが1つのアクティブスプリントに入り、ボードには完了して日数を過ぎたタスクを出さない") { env =>
    def sprintOf(key: String) = env.tasks.coreByKey(key).map(_.flatMap(_.sprintId))
    def boardKeys(t: String, pid: UUID) = env.get(t, s"/api/projects/$pid/board").map(r =>
      r._2.hcursor.downField("tasks").as[List[TaskDto]].toOption.getOrElse(Nil).map(_.key).toSet
    )
    for {
      a <- env.user("エージェント")
      (agent, at) = a
      key = "S" + UUID.randomUUID().toString.filter(_.isLetterOrDigit).toUpperCase.take(8)
      pid <- env.projects.create(key, "スプリントの確認", "", agent.id).map(_.toOption.get)
      // ヘルプデスクにする前: バックログのタスクと、計画中のスプリントのタスク
      planned <- env.post(
        at,
        s"/api/projects/$pid/sprints",
        SprintReq("計画中", None, None, None).asJson
      ).map(_._2.hcursor.get[UUID]("id").toOption.get)
      b1 <- env.post(
        at,
        s"/api/projects/$pid/tasks",
        CreateTaskReq("バックログのタスク").asJson
      ).map(_._2.hcursor.get[String]("key").toOption.get)
      p1 <- env.post(
        at,
        s"/api/projects/$pid/tasks",
        CreateTaskReq("計画中のタスク", sprintId = Some(planned)).asJson
      ).map(_._2.hcursor.get[String]("key").toOption.get)
      _ <- sprintOf(b1).map(sp => assertEquals(sp, None))
      _ <- env.put(at, s"/api/projects/$pid/helpdesk", HelpdeskSettingsReq(true, false, Nil, Some(7)).asJson).map(r =>
        assertEquals(r._1, Status.NoContent)
      )
      ss <- env.projects.sprints(pid, includeClosed = true)
      active = ss.filter(_.state == "active")
      _ = assertEquals(active.size, 1, "アクティブスプリントは1つ")
      sid = active.head.id
      _ <-
        (sprintOf(b1), sprintOf(p1)).tupled.map(x => assertEquals(x, (Some(sid), Some(sid)), "既存のタスクはすべてアクティブスプリントへ"))
      // 作成・バックログへの移動・別のスプリントの指定をしても、アクティブスプリントに入る
      n1 <- env.post(
        at,
        s"/api/projects/$pid/tasks",
        CreateTaskReq("新しいタスク").asJson
      ).map(_._2.hcursor.get[String]("key").toOption.get)
      _ <- sprintOf(n1).map(sp => assertEquals(sp, Some(sid)))
      t1 <- env.tasks.coreByKey(n1).map(_.get)
      _ <- env.post(at, s"/api/tasks/${t1.id}/move", MoveTaskReq(None, None, Some(true), None, None).asJson).map(r =>
        assertEquals(r._1, Status.Ok)
      )
      _ <- sprintOf(n1).map(sp => assertEquals(sp, Some(sid), "バックログには移らない"))
      _ <- env.call(at, Method.PATCH, s"/api/tasks/$n1", Some(Json.obj("sprintId" -> Json.Null)))
      _ <- sprintOf(n1).map(sp => assertEquals(sp, Some(sid)))
      // スプリントの操作は自動で管理するので受け付けない（DB でも完了させない）
      _ <- env.post(at, s"/api/projects/$pid/sprints/$sid/complete", CompleteSprintReq(None).asJson).map(r =>
        assertEquals(r._1, Status.BadRequest)
      )
      _ <- env.post(at, s"/api/projects/$pid/sprints", SprintReq("追加", None, None, None).asJson).map(r =>
        assertEquals(r._1, Status.BadRequest)
      )
      _ <- env.call(at, Method.DELETE, s"/api/projects/$pid/sprints/$sid").map(r =>
        assertEquals(r._1, Status.BadRequest)
      )
      direct <- env.projects.completeSprint(pid, sid, None).attempt
      _ = assert(direct.isLeft || direct.exists(_.isLeft), "DB でもアクティブスプリントを完了させない")
      // ボード: 完了したタスクは、設定の日数を過ぎると出さない
      done <- env.projects.statuses(pid).map(_.find(_.category == StatusCategory.Done).get)
      _ <- env.call(at, Method.PATCH, s"/api/tasks/$b1", Some(Json.obj("statusId" -> done.id.asJson))).map(r =>
        assertEquals(r._1, Status.Ok)
      )
      _ <- boardKeys(at, pid).map(ks => assertEquals(ks, Set(b1, p1, n1), "完了したばかりのタスクは出す"))
      _ <- env.put(at, s"/api/projects/$pid/helpdesk", HelpdeskSettingsReq(true, false, Nil, Some(0)).asJson)
      _ <- boardKeys(at, pid).map(ks => assertEquals(ks, Set(p1, n1), "日数を過ぎた完了のタスクは出さない"))
      bad <- env.put(at, s"/api/projects/$pid/helpdesk", HelpdeskSettingsReq(true, false, Nil, Some(-1)).asJson)
      _ = assertEquals(bad._1, Status.BadRequest)
      _ <- env.projects.sprints(pid, includeClosed = true).map(x => assertEquals(x.count(_.state == "active"), 1))
    } yield ()
  }

  withEnv("ヘルプデスク: ふつうのスプリント管理に切り替えると、問い合わせはアクティブスプリントに入り、エージェントがバックログへ移せる") { env =>
    def sprintOf(key: String) = env.tasks.coreByKey(key).map(_.flatMap(_.sprintId))
    def keyOf(r: (Status, Json)) = r._2.hcursor.get[String]("key").toOption.get
    for {
      a <- env.user("エージェント")
      (agent, at) = a
      r <- env.user("問い合わせする人")
      (requester, rt) = r
      key = "M" + UUID.randomUUID().toString.filter(_.isLetterOrDigit).toUpperCase.take(8)
      pid <- env.projects.create(key, "スプリントの切り替え", "", agent.id).map(_.toOption.get)
      _ <- env.put(at, s"/api/projects/$pid/helpdesk", HelpdeskSettingsReq(true, false, Nil).asJson)
      _ <- env.put(at, s"/api/projects/$pid/members", SetMemberReq(requester.id, Roles.Requester).asJson)
      sid <- env.projects.sprints(pid, includeClosed = false).map(_.find(_.state == "active").get.id)
      // ふつうのスプリント管理にする
      _ <- env.put(
        at,
        s"/api/projects/$pid/helpdesk",
        HelpdeskSettingsReq(true, false, Nil, manualSprints = Some(true)).asJson
      )
        .map(r => assertEquals(r._1, Status.NoContent))
      _ <- env.get(at, s"/api/projects/$pid/helpdesk").map(r =>
        assertEquals(r._2.as[HelpdeskSettingsDto].toOption.map(_.manualSprints), Some(true))
      )
      // 新しい問い合わせはアクティブスプリントに入る
      q1 <- env.post(rt, s"/api/help/projects/$pid/tasks", HelpRequestReq("問い合わせ 1", None).asJson).map(keyOf)
      _ <- sprintOf(q1).map(sp => assertEquals(sp, Some(sid)))
      // エージェントはバックログへ移せる. スプリントも作れる
      _ <- env.call(at, Method.PATCH, s"/api/tasks/$q1", Some(Json.obj("sprintId" -> Json.Null))).map(r =>
        assertEquals(r._1, Status.Ok)
      )
      _ <- sprintOf(q1).map(sp => assertEquals(sp, None, "バックログに移る"))
      _ <- env.post(at, s"/api/projects/$pid/sprints", SprintReq("次", None, None, None).asJson).map(r =>
        assertEquals(r._1, Status.Created, r._2.noSpaces)
      )
      // 自動の管理に戻すと、バックログのタスクもアクティブスプリントに集まる
      _ <- env.put(
        at,
        s"/api/projects/$pid/helpdesk",
        HelpdeskSettingsReq(true, false, Nil, manualSprints = Some(false)).asJson
      )
      _ <- sprintOf(q1).map(sp => assertEquals(sp, Some(sid)))
      _ <- env.call(at, Method.PATCH, s"/api/tasks/$q1", Some(Json.obj("sprintId" -> Json.Null)))
      _ <- sprintOf(q1).map(sp => assertEquals(sp, Some(sid), "自動の管理ではバックログに移らない"))
      // manualSprints を省いた保存では、今の設定を変えない
      _ <- env.put(
        at,
        s"/api/projects/$pid/helpdesk",
        HelpdeskSettingsReq(true, false, Nil, manualSprints = Some(true)).asJson
      )
      _ <- env.put(at, s"/api/projects/$pid/helpdesk", HelpdeskSettingsReq(true, false, Nil).asJson)
      _ <- env.projects.fixedSprint(pid).map(f => assert(!f, "省いたときは変えない"))
    } yield ()
  }

  withEnv("窓口のカンバン: \"ユーザ\"には自分に見える問い合わせ、エージェントにはすべてを、ステータスの並びつきで返す") { env =>
    def keys(t: String, pid: UUID) = env.get(t, s"/api/help/projects/$pid/tasks?done=true").map(
      _._2.as[List[HelpTaskDto]].toOption.get
    )
    for {
      a <- env.user("エージェント")
      (agent, at) = a
      r <- env.user("問い合わせる人")
      (rq, rt) = r
      key = "K" + UUID.randomUUID().toString.filter(_.isLetterOrDigit).toUpperCase.take(8)
      pid <- env.projects.create(key, "カンバン", "", agent.id).map(_.toOption.get)
      _ <- env.put(at, s"/api/projects/$pid/helpdesk", HelpdeskSettingsReq(true, false, Nil).asJson)
      _ <- env.put(at, s"/api/projects/$pid/members", SetMemberReq(rq.id, Roles.Requester).asJson)
      mine <- env.post(rt, s"/api/help/projects/$pid/tasks", HelpRequestReq("自分の問い合わせ", None).asJson)
        .map(_._2.hcursor.get[String]("key").toOption.get)
      other <- env.post(at, s"/api/projects/$pid/tasks", CreateTaskReq("社内のタスク").asJson)
        .map(_._2.hcursor.get[String]("key").toOption.get)
      forReq <- keys(rt, pid)
      _ = assertEquals(forReq.map(_.key), List(mine), "ユーザには自分に見えるものだけ")
      forAgent <- keys(at, pid)
      _ = assertEquals(forAgent.map(_.key).toSet, Set(mine, other), "エージェントにはすべて")
      sts <- env.projects.statuses(pid)
      _ = assertEquals(
        forAgent.map(_.statusPosition).toSet,
        forAgent.flatMap(t => sts.find(_.name == t.statusName).map(_.position)).toSet,
        "ステータスの並びを返す"
      )
    } yield ()
  }

  withEnv("窓口の共有: 自分のメールと同じドメインのグループにだけ共有でき、共有したグループの人はウォッチャーになる") { env =>
    val dom = s"${UUID.randomUUID().toString.take(6)}.example.jp"
    def gid(r: (Status, Json)) = r._2.hcursor.get[UUID]("id").toOption.get
    def shares(j: Json) = j.as[HelpSharesDto].toOption.get
    for {
      a <- env.user("エージェント")
      (agent, at) = a
      r1 <- env.user("A社 一郎", Some(s"ichiro@$dom"))
      (u1, t1) = r1
      r2 <- env.user("A社 二郎", Some(s"jiro@$dom"))
      (u2, t2) = r2
      key = "D" + UUID.randomUUID().toString.filter(_.isLetterOrDigit).toUpperCase.take(8)
      pid <- env.projects.create(key, "ドメイン", "", agent.id).map(_.toOption.get)
      _ <- env.put(at, s"/api/projects/$pid/helpdesk", HelpdeskSettingsReq(true, false, Nil).asJson)
      _ <- List(u1, u2).traverse_(u =>
        env.put(at, s"/api/projects/$pid/members", SetMemberReq(u.id, Roles.Requester).asJson)
      )
      gA <- env.post(
        at,
        s"/api/projects/$pid/requester-groups",
        RequesterGroupReq("A社", None, Some("@" + dom.toUpperCase)).asJson
      ).map(gid)
      gAcc <- env.post(at, s"/api/projects/$pid/requester-groups", RequesterGroupReq("経理部", Some(gA)).asJson).map(gid)
      gB <- env.post(
        at,
        s"/api/projects/$pid/requester-groups",
        RequesterGroupReq("B社", None, Some("b-sha.example.com")).asJson
      ).map(gid)
      _ <- env.put(at, s"/api/projects/$pid/requester-groups/$gAcc/members", GroupMemberReq(u2.id).asJson)
      req <- env.post(t1, s"/api/help/projects/$pid/tasks", HelpRequestReq("プリンター", None).asJson)
      k = req._2.hcursor.get[String]("key").toOption.get
      // 共有できるのは同じドメインのグループ（子は親のドメインを引き継ぐ）だけ
      opt <- env.get(t1, s"/api/help/tasks/$k/shares").map(r => shares(r._2))
      _ = assert(opt.canShare)
      _ = assertEquals(opt.options.map(_.groupId).toSet, Set(gA, gAcc))
      _ <- env.put(t1, s"/api/help/tasks/$k/shares", HelpSharesReq(List(gB)).asJson).map(r =>
        assertEquals(r._1, Status.Forbidden)
      )
      _ <- env.get(t2, s"/api/help/tasks/$k").map(r => assertEquals(r._1, Status.NotFound, "共有する前は見えない"))
      sh <- env.put(t1, s"/api/help/tasks/$k/shares", HelpSharesReq(List(gA)).asJson)
      _ = assertEquals(sh._1, Status.Ok)
      _ <- env.get(t2, s"/api/help/tasks/$k").map(r => assertEquals(r._1, Status.Ok, "親のグループに共有すると子のメンバーにも見える"))
      task <- env.tasks.coreByKey(k).map(_.get)
      ws <- env.tasks.watchers(task.id)
      _ = assert(ws.contains(u2.id), "共有したグループの人はウォッチャーになる")
      n2 <- env.activity.list(u2.id, Nil, unreadOnly = false, List(pid), None, 50)
      _ = assert(n2.items.exists(_.kind == NotificationKind.Shared))
      // ほかの人の問い合わせは共有できない
      _ <- env.get(t2, s"/api/help/tasks/$k/shares").map(r => assert(!shares(r._2).canShare))
      _ <- env.put(t2, s"/api/help/tasks/$k/shares", HelpSharesReq(List(gAcc)).asJson).map(r =>
        assertEquals(r._1, Status.Forbidden)
      )
      // エージェントが共有したもの（B社）は"ユーザ"には外せない。自分の共有（A社）は外せる
      _ <- env.put(at, s"/api/tasks/$k/shares", TaskSharesReq(List(gA, gB), Nil, notifyNew = false).asJson).map(r =>
        assertEquals(r._1, Status.Ok)
      )
      cur <- env.get(t1, s"/api/help/tasks/$k/shares").map(r =>
        shares(r._2).current.map(c => c.groupId -> c.removable).toMap
      )
      _ = assertEquals(cur, Map(gA -> true, gB -> false), "変わらない共有は共有した人も変わらない")
      _ <-
        env.put(t1, s"/api/help/tasks/$k/shares", HelpSharesReq(Nil).asJson).map(r => assertEquals(r._1, Status.Ok))
      left <- env.help.groupShares(task.id).map(_.map(_._1).toSet)
      _ = assertEquals(left, Set(gB))
      // エージェントは watch=false でウォッチャーにしないで共有できる
      other <- env.post(
        at,
        s"/api/projects/$pid/tasks",
        CreateTaskReq("お知らせ").asJson
      ).map(_._2.hcursor.get[String]("key").toOption.get)
      _ <- env.put(
        at,
        s"/api/tasks/$other/shares",
        TaskSharesReq(List(gAcc), Nil, notifyNew = false, watch = Some(false)).asJson
      )
      ot <- env.tasks.coreByKey(other).map(_.get)
      ws2 <- env.tasks.watchers(ot.id)
      _ = assert(!ws2.contains(u2.id))
      // 作成と同時に共有する（候補は同じドメインのグループ。違うドメインを含めば作らない）
      os <- env.get(
        t1,
        s"/api/help/projects/$pid/share-options"
      ).map(_._2.as[List[HelpShareItemDto]].toOption.get.map(_.groupId).toSet)
      _ = assertEquals(os, Set(gA, gAcc))
      before <- env.help.visibleTasks(pid, u1.id, done = true).map(_.size)
      ng <- env.post(t1, s"/api/help/projects/$pid/tasks", HelpRequestReq("B社にも", None, Some(List(gB))).asJson)
      _ = assertEquals(ng._1, Status.Forbidden)
      _ <- env.help.visibleTasks(pid, u1.id, done = true).map(n => assertEquals(n.size, before, "共有できないときは作らない"))
      cr <- env.post(t1, s"/api/help/projects/$pid/tasks", HelpRequestReq("経理部にも見せる", None, Some(List(gAcc))).asJson)
      _ = assertEquals(cr._1, Status.Created)
      ck = cr._2.hcursor.get[String]("key").toOption.get
      _ <- env.get(t2, s"/api/help/tasks/$ck").map(r => assertEquals(r._1, Status.Ok, "作成と同時に共有したグループの人に見える"))
      ct <- env.tasks.coreByKey(ck).map(_.get)
      _ <- env.tasks.watchers(ct.id).map(w => assert(w.contains(u2.id) && w.contains(u1.id)))
      _ <- env.get(t1, s"/api/help/tasks/$ck/shares").map(r =>
        assertEquals(shares(r._2).current.map(c => c.groupId -> c.removable), List(gAcc -> true))
      )
    } yield ()
  }

  withEnv("作成と同時の共有: 自分が入っているグループと、そのほかのメンバーに共有でき、ほかの人には共有できない") { env =>
    for {
      a <- env.user("エージェント")
      (agent, at) = a
      r1 <- env.user("一郎")
      (u1, t1) = r1
      r2 <- env.user("二郎")
      (u2, t2) = r2
      r3 <- env.user("三郎")
      (u3, t3) = r3
      key = "S" + UUID.randomUUID().toString.filter(_.isLetterOrDigit).toUpperCase.take(8)
      pid <- env.projects.create(key, "共有", "", agent.id).map(_.toOption.get)
      _ <- env.put(at, s"/api/projects/$pid/helpdesk", HelpdeskSettingsReq(true, false, Nil).asJson)
      _ <- List(u1, u2, u3).traverse_(u =>
        env.put(at, s"/api/projects/$pid/members", SetMemberReq(u.id, Roles.Requester).asJson)
      )
      // ドメインを決めていないグループでも、入っていれば共有できる
      g <- env.post(at, s"/api/projects/$pid/requester-groups", RequesterGroupReq("総務", None).asJson)
        .map(_._2.hcursor.get[UUID]("id").toOption.get)
      other <- env.post(at, s"/api/projects/$pid/requester-groups", RequesterGroupReq("営業", None).asJson)
        .map(_._2.hcursor.get[UUID]("id").toOption.get)
      _ <- List(u1, u2).traverse_(u =>
        env.put(at, s"/api/projects/$pid/requester-groups/$g/members", GroupMemberReq(u.id).asJson)
      )
      _ <- env.put(at, s"/api/projects/$pid/requester-groups/$other/members", GroupMemberReq(u3.id).asJson)
      gs <- env.get(t1, s"/api/help/projects/$pid/share-options").map(_._2.as[List[HelpShareItemDto]].toOption.get)
      _ = assertEquals(gs.map(_.groupId), List(g))
      us <- env.get(t1, s"/api/help/projects/$pid/share-user-options").map(_._2.as[List[HelpShareUserDto]].toOption.get)
      _ = assertEquals(us.map(_.userId), List(u2.id), "同じグループのほかの人だけ（自分は除く）")
      // ほかのグループの人・ほかのグループには共有できない（作らない）
      ng1 <-
        env.post(t1, s"/api/help/projects/$pid/tasks", HelpRequestReq("三郎にも", None, userIds = Some(List(u3.id))).asJson)
      _ = assertEquals(ng1._1, Status.Forbidden)
      ng2 <- env.post(t1, s"/api/help/projects/$pid/tasks", HelpRequestReq("営業にも", None, Some(List(other))).asJson)
      _ = assertEquals(ng2._1, Status.Forbidden)
      _ <- env.help.visibleTasks(pid, u1.id, done = true).map(l => assertEquals(l.size, 0, "共有できないときは作らない"))
      cr <-
        env.post(t1, s"/api/help/projects/$pid/tasks", HelpRequestReq("二郎にも", None, userIds = Some(List(u2.id))).asJson)
      _ = assertEquals(cr._1, Status.Created)
      ck = cr._2.hcursor.get[String]("key").toOption.get
      _ <- env.get(t2, s"/api/help/tasks/$ck").map(r => assertEquals(r._1, Status.Ok, "共有した人に見える"))
      _ <- env.get(t3, s"/api/help/tasks/$ck").map(r => assertEquals(r._1, Status.NotFound, "ほかの人には見えない"))
      ct <- env.tasks.coreByKey(ck).map(_.get)
      _ <- env.tasks.watchers(ct.id).map(w => assert(w.contains(u2.id)))
      sh <- env.get(t1, s"/api/help/tasks/$ck/shares").map(_._2.as[HelpSharesDto].toOption.get)
      _ = assertEquals(sh.users.map(u => u.userId -> u.removable), List(u2.id -> true))
      _ = assertEquals(sh.options.map(_.groupId), List(g))
      _ = assert(sh.userOptions.isEmpty)
      // グループの共有だけを変えても（userIds を省く）、人の共有は残る
      s2 <- env.put(
        t1,
        s"/api/help/tasks/$ck/shares",
        HelpSharesReq(List(g)).asJson
      ).map(_._2.as[HelpSharesDto].toOption.get)
      _ = assertEquals((s2.current.map(_.groupId), s2.users.map(_.userId)), (List(g), List(u2.id)))
      // 人の共有をやめる
      s3 <- env.put(t1, s"/api/help/tasks/$ck/shares", HelpSharesReq(List(g), Some(Nil)).asJson)
        .map(_._2.as[HelpSharesDto].toOption.get)
      _ = assertEquals(s3.users, Nil)
      // 共有された人は、共有を変えられない
      _ <- env.put(t2, s"/api/help/tasks/$ck/shares", HelpSharesReq(Nil, Some(List(u1.id))).asJson)
        .map(r => assertEquals(r._1, Status.Forbidden))
      // 「所属しないユーザにも公開」にしたグループには、入っていなくても共有できる（名前を変えても公開のまま）
      _ <- env.put(
        at,
        s"/api/projects/$pid/requester-groups/$other",
        RequesterGroupReq("営業", None, openToAll = Some(true)).asJson
      ).map(r => assertEquals(r._1, Status.NoContent))
      _ <- env.put(at, s"/api/projects/$pid/requester-groups/$other", RequesterGroupReq("営業部", None).asJson)
      gs2 <- env.get(t1, s"/api/help/projects/$pid/share-options").map(_._2.as[List[HelpShareItemDto]].toOption.get)
      _ = assertEquals(gs2.map(_.groupId).toSet, Set(g, other))
      us2 <-
        env.get(t1, s"/api/help/projects/$pid/share-user-options").map(_._2.as[List[HelpShareUserDto]].toOption.get)
      _ = assertEquals(us2.map(_.userId), List(u2.id), "公開のグループの人には、個人では共有できない")
      ok <- env.post(t1, s"/api/help/projects/$pid/tasks", HelpRequestReq("営業にも", None, Some(List(other))).asJson)
      _ = assertEquals(ok._1, Status.Created)
      _ <- env.get(t3, s"/api/help/tasks/${ok._2.hcursor.get[String]("key").toOption.get}")
        .map(r => assertEquals(r._1, Status.Ok, "公開のグループの人に見える"))
    } yield ()
  }

  withEnv("問い合わせのフォーム: 選んだカスタムフィールドだけを入力でき、必須を確かめ、値は\"ユーザ\"にも見える") { env =>
    for {
      a <- env.user("エージェント")
      (agent, at) = a
      r <- env.user("ユーザ")
      (u, rt) = r
      key = "F" + UUID.randomUUID().toString.filter(_.isLetterOrDigit).toUpperCase.take(8)
      pid <- env.projects.create(key, "フォーム", "", agent.id).map(_.toOption.get)
      _ <- env.put(at, s"/api/projects/$pid/helpdesk", HelpdeskSettingsReq(true, false, Nil).asJson)
      _ <- env.put(at, s"/api/projects/$pid/members", SetMemberReq(u.id, Roles.Requester).asJson)
      pc <- env.post(
        at,
        s"/api/projects/$pid/fields",
        CustomFieldReq("PC の番号", FieldKind.Text, Nil, required = true, Some(true), Some("本体のシールの番号")).asJson
      ).map(_._2.as[CustomFieldDto].toOption.get)
      urg <- env.post(
        at,
        s"/api/projects/$pid/fields",
        CustomFieldReq("緊急度", FieldKind.Select, List("高", "低"), required = false, Some(true)).asJson
      ).map(_._2.as[CustomFieldDto].toOption.get)
      cost <- env.post(
        at,
        s"/api/projects/$pid/fields",
        CustomFieldReq("社内の見積もり", FieldKind.Text, Nil, required = false).asJson
      ).map(_._2.as[CustomFieldDto].toOption.get)
      form <- env.get(rt, s"/api/help/projects/$pid/form").map(_._2.as[List[CustomFieldDto]].toOption.get)
      _ = assertEquals(form.map(_.name), List("PC の番号", "緊急度"), "フォームに出す項目だけ（並び順のとおり）")
      _ = assertEquals(form.head.helpHint, "本体のシールの番号")
      noReq <- env.post(
        rt,
        s"/api/help/projects/$pid/tasks",
        HelpRequestReq("動かない", None, fields = Some(Map(urg.id.toString -> "高".asJson))).asJson
      )
      _ = assertEquals(noReq._1, Status.BadRequest, "必須の項目が空")
      hidden <- env.post(
        rt,
        s"/api/help/projects/$pid/tasks",
        HelpRequestReq(
          "動かない",
          None,
          fields = Some(Map(pc.id.toString -> "A-1".asJson, cost.id.toString -> "10万".asJson))
        ).asJson
      )
      _ = assertEquals(hidden._1, Status.BadRequest, "フォームにない項目は入力できない")
      badOpt <- env.post(
        rt,
        s"/api/help/projects/$pid/tasks",
        HelpRequestReq(
          "動かない",
          None,
          fields = Some(Map(pc.id.toString -> "A-1".asJson, urg.id.toString -> "最高".asJson))
        ).asJson
      )
      _ = assertEquals(badOpt._1, Status.BadRequest, "選択肢にない値")
      ok <- env.post(
        rt,
        s"/api/help/projects/$pid/tasks",
        HelpRequestReq(
          "動かない",
          None,
          fields = Some(Map(pc.id.toString -> "A-1".asJson, urg.id.toString -> "高".asJson))
        ).asJson
      )
      _ = assertEquals(ok._1, Status.Created)
      k = ok._2.hcursor.get[String]("key").toOption.get
      // エージェントが社内の項目を入れても、"ユーザ"にはフォームの項目だけを見せる
      t <- env.tasks.coreByKey(k).map(_.get)
      _ <- env.call(
        at,
        Method.PATCH,
        s"/api/tasks/$k",
        Some(Json.obj("fields" -> Json.obj(cost.id.toString -> "10万".asJson)))
      )
      det <- env.get(rt, s"/api/help/tasks/$k").map(_._2.as[HelpTaskDetailDto].toOption.get)
      _ =
        assertEquals(
          det.fields,
          List(
            HelpFieldValueDto("PC の番号", "A-1".asJson, FieldKind.Text),
            HelpFieldValueDto("緊急度", "高".asJson, FieldKind.Select)
          )
        )
      ag <- env.get(at, s"/api/tasks/${t.id}").map(_._2.as[TaskDetailDto].toOption.get.fields)
      _ = assertEquals(ag.get(cost.id.toString), Some("10万".asJson))
    } yield ()
  }

  withEnv("URL・日時のフィールド: http(s) の URL とタイムゾーン付きの日時だけを受け付け、窓口では種類を添えて返す") { env =>
    for {
      a <- env.user("エージェント")
      (agent, at) = a
      r <- env.user("ユーザ")
      (u, rt) = r
      key = "D" + UUID.randomUUID().toString.filter(_.isLetterOrDigit).toUpperCase.take(8)
      pid <- env.projects.create(key, "URL と日時", "", agent.id).map(_.toOption.get)
      _ <- env.put(at, s"/api/projects/$pid/helpdesk", HelpdeskSettingsReq(true, false, Nil).asJson)
      _ <- env.put(at, s"/api/projects/$pid/members", SetMemberReq(u.id, Roles.Requester).asJson)
      url <- env.post(
        at,
        s"/api/projects/$pid/fields",
        CustomFieldReq("画面URL", FieldKind.Url, Nil, required = false, Some(true)).asJson
      )
        .map(_._2.as[CustomFieldDto].toOption.get)
      at0 <- env.post(
        at,
        s"/api/projects/$pid/fields",
        CustomFieldReq("発生時刻", FieldKind.DateTime, Nil, required = false, Some(true)).asJson
      ).map(_._2.as[CustomFieldDto].toOption.get)
      _ = assertEquals((url.kind, at0.kind), (FieldKind.Url, FieldKind.DateTime))
      send = (u0: String, t0: String) =>
        env.post(
          rt,
          s"/api/help/projects/$pid/tasks",
          HelpRequestReq(
            "見られない",
            None,
            fields = Some(Map(url.id.toString -> u0.asJson, at0.id.toString -> t0.asJson))
          ).asJson
        )
      bad <- List(
        ("javascript:alert(1)", "2026-12-11T14:30:00+09:00"),
        ("https://", "2026-12-11T14:30:00+09:00"),
        ("https://example.com/a", "2026-12-11 14:30"),
        ("https://example.com/a", "2026-12-11T14:30:00")
      ).traverse((a, b) => send(a, b).map(_._1))
      _ = assertEquals(bad, List.fill(4)(Status.BadRequest), "URL は http(s)、日時はタイムゾーン付き")
      ok <- send("https://example.com/a?b=1", "2026-12-11T14:30:00+09:00")
      _ = assertEquals(ok._1, Status.Created)
      k = ok._2.hcursor.get[String]("key").toOption.get
      det <- env.get(rt, s"/api/help/tasks/$k").map(_._2.as[HelpTaskDetailDto].toOption.get)
      _ = assertEquals(
        det.fields,
        List(
          HelpFieldValueDto("画面URL", "https://example.com/a?b=1".asJson, FieldKind.Url),
          HelpFieldValueDto("発生時刻", "2026-12-11T14:30:00+09:00".asJson, FieldKind.DateTime)
        )
      )
      // 検索（field:名前=値）は文字列の一部で探せる
      hits <-
        env.get(at, s"/api/search?projectId=$pid&q=${java.net.URLEncoder.encode("field:発生時刻=2026-12-11", "UTF-8")}")
      _ = assert(hits._2.noSpaces.contains(k), hits._2.noSpaces.take(300))
      // キーワードの検索でも、カスタムフィールドの値に当たる
      words <- env.get(at, s"/api/search?projectId=$pid&q=${java.net.URLEncoder.encode("example.com", "UTF-8")}")
      _ = assert(words._2.noSpaces.contains(k), words._2.noSpaces.take(300))
      // 窓口の検索でも、フォームの項目で探せる（"ユーザ"）
      portal <- env.get(
        rt,
        s"/api/help/projects/$pid/search?q=${java.net.URLEncoder.encode("field:画面URL=example.com", "UTF-8")}"
      )
      _ = assert(portal._2.noSpaces.contains(k), portal._2.noSpaces.take(300))
    } yield ()
  }

  withEnv("MCP: \"ユーザ\"が自分のキーで窓口を探し、フォームを読み、問い合わせを作れる") { env =>
    def tool(key: String, name: String, args: Json) =
      env.callKey(
        key,
        Method.POST,
        "/mcp",
        Some(Json.obj(
          "jsonrpc" -> "2.0".asJson,
          "id" -> 1.asJson,
          "method" -> "tools/call".asJson,
          "params" -> Json.obj("name" -> name.asJson, "arguments" -> args)
        ))
      ).map { r =>
        val c = r._2.hcursor.downField("result")
        (
          c.get[Boolean]("isError").getOrElse(false),
          c.downField("content").downArray.get[String]("text").getOrElse(r._2.noSpaces)
        )
      }
    for {
      a <- env.user("エージェント")
      (agent, at) = a
      r <- env.user("ユーザ")
      (u, rt) = r
      key = "M" + UUID.randomUUID().toString.filter(_.isLetterOrDigit).toUpperCase.take(8)
      pid <- env.projects.create(key, "MCPの窓口", "", agent.id).map(_.toOption.get)
      _ <- env.put(at, s"/api/projects/$pid/helpdesk", HelpdeskSettingsReq(true, false, Nil).asJson)
      _ <- env.put(at, s"/api/projects/$pid/members", SetMemberReq(u.id, Roles.Requester).asJson)
      _ <- env.post(
        at,
        s"/api/projects/$pid/fields",
        CustomFieldReq("画面URL", FieldKind.Url, Nil, required = true, Some(true)).asJson
      )
      g <- env.post(
        at,
        s"/api/projects/$pid/requester-groups",
        RequesterGroupReq("総務", None, openToAll = Some(true)).asJson
      )
        .map(_._2.hcursor.get[UUID]("id").toOption.get)
      k <- env.post(rt, "/api/me/api-keys", CreateApiKeyReq("skakapo", List("read", "write"), None, Some(1)).asJson)
        .map(_._2.hcursor.get[String]("key").toOption.get)
      ps <- tool(k, "list_help_projects", Json.obj())
      _ = assert(!ps._1 && ps._2.contains(key), ps)
      form <- tool(k, "get_help_form", Json.obj("projectKey" -> key.toLowerCase.asJson))
      _ = assert(!form._1 && form._2.contains("画面URL") && form._2.contains("総務"), form)
      // 必須のフィールドがない・知らないフィールド・共有できない先は、作らずにエラー
      ng1 <- tool(k, "create_help_request", Json.obj("projectKey" -> key.asJson, "title" -> "URLなし".asJson))
      _ = assert(ng1._1, ng1)
      ng2 <- tool(
        k,
        "create_help_request",
        Json.obj("projectKey" -> key.asJson, "title" -> "x".asJson, "fields" -> Json.obj("ないもの" -> "1".asJson))
      )
      _ = assert(ng2._1 && ng2._2.contains("ないもの"), ng2)
      ng3 <- tool(
        k,
        "create_help_request",
        Json.obj("projectKey" -> key.asJson, "title" -> "x".asJson, "groups" -> List("営業").asJson)
      )
      _ = assert(ng3._1 && ng3._2.contains("営業"), ng3)
      _ <- env.help.visibleTasks(pid, u.id, done = true).map(l => assertEquals(l.size, 0))
      ok <- tool(
        k,
        "create_help_request",
        Json.obj(
          "projectKey" -> key.asJson,
          "title" -> "画面が崩れる".asJson,
          "description" -> "**手順**: 開くだけ".asJson,
          "fields" -> Json.obj("画面URL" -> "https://example.com/a".asJson),
          "groups" -> List("総務").asJson
        )
      )
      _ = assert(!ok._1 && ok._2.contains("で受け付けました") && ok._2.contains("/help/t/"), ok)
      tk = ok._2.takeWhile(_ != ' ')
      t <- env.tasks.coreByKey(tk).map(_.get)
      _ = assertEquals((t.reporterId, t.assigneeId), (Some(u.id), Some(agent.id)), "起票者はキーの持ち主、担当者はリーダー")
      _ <- env.get(rt, s"/api/help/tasks/$tk").map(x => assertEquals(x._1, Status.Ok))
      sh <- env.get(rt, s"/api/help/tasks/$tk/shares").map(_._2.as[HelpSharesDto].toOption.get)
      _ = assertEquals(sh.current.map(_.groupId), List(g))
    } yield ()
  }

  withEnv("代理の起票: 窓口のエージェントであるエージェント専用アカウントだけが、窓口のメンバーの代理で問い合わせを作れる") { env =>
    def tool(key: String, name: String, args: Json) =
      env.callKey(
        key,
        Method.POST,
        "/mcp",
        Some(Json.obj(
          "jsonrpc" -> "2.0".asJson,
          "id" -> 1.asJson,
          "method" -> "tools/call".asJson,
          "params" -> Json.obj("name" -> name.asJson, "arguments" -> args)
        ))
      ).map { r =>
        val c = r._2.hcursor.downField("result")
        (
          c.get[Boolean]("isError").getOrElse(false),
          c.downField("content").downArray.get[String]("text").getOrElse(r._2.noSpaces)
        )
      }
    val mail = s"daiko-${UUID.randomUUID().toString.take(8)}@example.com"
    for {
      a <- env.user("管理者")
      (adm, at) = a
      _ <- env.users.update(adm.id, Some(true), None)
      r <- env.user("依頼 太郎", Some(mail))
      (u, rt) = r
      o <- env.user("部外 次郎")
      (other, _) = o
      key = "B" + UUID.randomUUID().toString.filter(_.isLetterOrDigit).toUpperCase.take(8)
      pid <- env.projects.create(key, "代理の窓口", "", adm.id).map(_.toOption.get)
      _ <- env.put(at, s"/api/projects/$pid/helpdesk", HelpdeskSettingsReq(true, false, Nil).asJson)
      _ <- env.put(at, s"/api/projects/$pid/members", SetMemberReq(u.id, Roles.Requester).asJson)
      // 依頼者だけが入っているグループ（公開しない）
      g <- env.post(at, s"/api/projects/$pid/requester-groups", RequesterGroupReq("総務", None).asJson)
        .map(_._2.hcursor.get[UUID]("id").toOption.get)
      _ <- env.put(at, s"/api/projects/$pid/requester-groups/$g/members", GroupMemberReq(u.id).asJson)
      ag <- env.post(
        at,
        "/api/admin/agents",
        CreateAgentReq("skakapo").asJson
      ).map(_._2.hcursor.get[UUID]("id").toOption.get)
      ak <- env.post(
        at,
        s"/api/admin/agents/$ag/keys",
        CreateApiKeyReq("skakapo", List("read", "write"), None, Some(1)).asJson
      )
        .map(_._2.hcursor.get[String]("key").toOption.get)
      uk <- env.post(rt, "/api/me/api-keys", CreateApiKeyReq("mine", List("read", "write"), None, Some(1)).asJson)
        .map(_._2.hcursor.get[String]("key").toOption.get)
      req = (by: UUID) => HelpRequestReq("代理", None, onBehalfOf = Some(by)).asJson
      // エージェント専用アカウントでない人は、代理で起票できない
      _ <- env.callKey(uk, Method.POST, s"/api/help/projects/$pid/tasks", Some(req(adm.id)))
        .map(x => assertEquals(x._1, Status.Forbidden))
      // 窓口に"ユーザ"として入っているだけの専用アカウントも不可（エージェントであること）
      _ <- env.put(at, s"/api/projects/$pid/members", SetMemberReq(ag, Roles.Requester).asJson)
      _ <- env.callKey(ak, Method.POST, s"/api/help/projects/$pid/tasks", Some(req(u.id)))
        .map(x => assertEquals(x._1, Status.Forbidden))
      _ <- env.put(at, s"/api/projects/$pid/members", SetMemberReq(ag, "edit").asJson)
      // 窓口のメンバーでない人の代理はできない
      _ <- env.callKey(ak, Method.POST, s"/api/help/projects/$pid/tasks", Some(req(other.id)))
        .map(x => assertEquals(x._1, Status.BadRequest))
      _ <- env.help.visibleTasks(pid, u.id, done = true).map(l => assertEquals(l.size, 0))
      // MCP で、依頼者をメールで指定し、依頼者のグループに共有して起票する
      ok <- tool(
        ak,
        "create_help_request",
        Json.obj(
          "projectKey" -> key.asJson,
          "title" -> "プリンターが動かない".asJson,
          "requester" -> mail.asJson,
          "groups" -> List("総務").asJson
        )
      )
      _ = assert(!ok._1 && ok._2.contains("で受け付けました"), ok)
      tk = ok._2.takeWhile(_ != ' ')
      t <- env.tasks.coreByKey(tk).map(_.get)
      _ = assertEquals(t.reporterId, Some(u.id), "起票者は依頼者")
      _ <- env.get(rt, s"/api/help/tasks/$tk").map(x => assertEquals(x._1, Status.Ok, "依頼者の窓口に見える"))
      sh <- env.get(rt, s"/api/help/tasks/$tk/shares").map(_._2.as[HelpSharesDto].toOption.get)
      _ = assertEquals(sh.current.map(c => c.groupId -> c.removable), List(g -> true), "共有は依頼者のもの（依頼者が外せる）")
      cs <- env.get(at, s"/api/tasks/$tk/comments").map(_._2.noSpaces)
      _ = assert(cs.contains("代理で起票しました"), cs)
      // 見つからない依頼者
      ng <- tool(
        ak,
        "create_help_request",
        Json.obj("projectKey" -> key.asJson, "title" -> "x".asJson, "requester" -> "nobody@example.com".asJson)
      )
      _ = assert(ng._1, ng)
    } yield ()
  }

  withEnv("フォームの並び: 標準の項目とカスタムフィールドを混ぜて並べ、窓口には窓口の項目だけを返す") { env =>
    for {
      a <- env.user("エージェント")
      (agent, at) = a
      r <- env.user("ユーザ")
      (u, rt) = r
      key = "O" + UUID.randomUUID().toString.filter(_.isLetterOrDigit).toUpperCase.take(8)
      pid <- env.projects.create(key, "並び", "", agent.id).map(_.toOption.get)
      _ <- env.put(at, s"/api/projects/$pid/helpdesk", HelpdeskSettingsReq(true, false, Nil).asJson)
      _ <- env.put(at, s"/api/projects/$pid/members", SetMemberReq(u.id, Roles.Requester).asJson)
      pub <- env.post(
        at,
        s"/api/projects/$pid/fields",
        CustomFieldReq("画面URL", FieldKind.Url, Nil, required = false, Some(true)).asJson
      )
        .map(_._2.as[CustomFieldDto].toOption.get)
      inner <-
        env.post(at, s"/api/projects/$pid/fields", CustomFieldReq("社内メモ", FieldKind.Text, Nil, required = false).asJson)
          .map(_._2.as[CustomFieldDto].toOption.get)
      (fp, fi) = (FormLayout.field(pub.id), FormLayout.field(inner.id))
      // 何も決めていなければ既定の並び（カスタムフィールドは末尾）
      d <- env.get(rt, s"/api/help/projects/$pid/form-layout").map(_._2.as[List[String]].toOption.get)
      _ = assertEquals(d, List("title", "description", fp))
      // 知らない項目・重なった項目・窓口にない標準の項目は受け付けない
      bad <- List(
        FormLayoutDto(task = List("title", "nope")),
        FormLayoutDto(task = List("title", "title")),
        FormLayoutDto(help = List("assignee")),
        FormLayoutDto(help = List(FormLayout.field(UUID.randomUUID())))
      ).traverse(l => env.put(at, s"/api/projects/$pid/form-layout", l.asJson).map(_._1))
      _ = assertEquals(bad, List.fill(4)(Status.BadRequest))
      // "ユーザ"は並びを変えられない（エージェント向けの API は見えない）
      forbidden <- env.put(rt, s"/api/projects/$pid/form-layout", FormLayoutDto(help = List(fp)).asJson)
      _ = assertEquals(forbidden._1, Status.NotFound, "エージェント向けの API は\"ユーザ\"には見えない")
      ok <- env.put(
        at,
        s"/api/projects/$pid/form-layout",
        FormLayoutDto(task = List(fi, "title", FormLayout.More, "priority"), help = List(fp, "title", fi)).asJson
      )
      _ = assertEquals(ok._1, Status.NoContent)
      // 窓口: 窓口に出さないフィールドは除き、並びにない標準の項目は末尾に足す
      h <- env.get(rt, s"/api/help/projects/$pid/form-layout").map(_._2.as[List[String]].toOption.get)
      _ = assertEquals(h, List(fp, "title", "description"))
      // 作成フォーム: 保存した並び（meta の layout）
      m <- env.get(at, s"/api/projects/$pid/meta").map(_._2.as[ProjectMetaDto].toOption.get)
      _ = assertEquals(m.layout.task, List(fi, "title", FormLayout.More, "priority"))
      _ = assertEquals(
        FormLayout.task(m.layout.task, m.fields),
        List(
          fi,
          "title",
          FormLayout.More,
          "priority",
          "type",
          "status",
          "assignee",
          "sprint",
          "due",
          "description",
          "start",
          "labels",
          fp
        )
      )
    } yield ()
  }

  withEnv("窓口のフォームの標準の項目: 設定で出した優先度・期日だけを受け取り、出していなければ無視する") { env =>
    val req = HelpRequestReq("急ぎ", None, priority = Some(Priority.Highest), dueDate = Some("2027-01-15"))
    def made(t: String, k: String) = env.get(t, s"/api/tasks/$k").map(_._2.as[TaskDetailDto].toOption.get.task)
    for {
      a <- env.user("エージェント")
      (agent, at) = a
      r <- env.user("ユーザ")
      (u, rt) = r
      pid <- env.projects.create(TestKeys.project("Q"), "標準の項目", "", agent.id).map(_.toOption.get)
      _ <- env.put(at, s"/api/projects/$pid/helpdesk", HelpdeskSettingsReq(true, false, Nil).asJson)
      _ <- env.put(at, s"/api/projects/$pid/members", SetMemberReq(u.id, Roles.Requester).asJson)
      // 出していなければ、優先度・期日は無視する（既定の優先度・期日なし）
      off <-
        env.post(rt, s"/api/help/projects/$pid/tasks", req.asJson).map(_._2.hcursor.get[String]("key").toOption.get)
      t0 <- made(at, off)
      _ = assertEquals((t0.priority, t0.dueDate), (Priority.Medium, None))
      // 知らない標準の項目は設定できない
      bad <- env.put(at, s"/api/projects/$pid/form-layout", FormLayoutDto(helpExtras = List("assignee")).asJson)
      _ = assertEquals(bad._1, Status.BadRequest)
      ok <- env.put(at, s"/api/projects/$pid/form-layout", FormLayoutDto(helpExtras = List("due", "priority")).asJson)
      _ = assertEquals(ok._1, Status.NoContent)
      h <- env.get(rt, s"/api/help/projects/$pid/form-layout").map(_._2.as[List[String]].toOption.get)
      _ = assertEquals(h, List("title", "description", "priority", "due"))
      on <- env.post(rt, s"/api/help/projects/$pid/tasks", req.asJson).map(_._2.hcursor.get[String]("key").toOption.get)
      t1 <- made(at, on)
      _ = assertEquals((t1.priority, t1.dueDate), (Priority.Highest, Some("2027-01-15")))
      // 正しくない優先度は断る
      wrong <- env.post(rt, s"/api/help/projects/$pid/tasks", req.copy(priority = Some("urgent")).asJson)
      _ = assertEquals(wrong._1, Status.BadRequest)
    } yield ()
  }

  withEnv("新しい問い合わせの内容に貼った画像: 送信前は本人だけが見られ、送信すると問い合わせの添付になる") { env =>
    val png = Array[Byte](-119, 80, 78, 71, 13, 10, 26, 10, 1, 2, 3)
    def imgDoc(src: String) = Json.obj(
      "type" -> "doc".asJson,
      "content" -> Json.arr(
        Json.obj(
          "type" -> "paragraph".asJson,
          "content" -> Json.arr(Json.obj("type" -> "text".asJson, "text" -> "画面です".asJson))
        ),
        Json.obj("type" -> "image".asJson, "attrs" -> Json.obj("src" -> src.asJson, "alt" -> "画面".asJson))
      )
    )
    for {
      a <- env.user("エージェント")
      (agent, at) = a
      r1 <- env.user("ユーザ 一郎")
      (u1, t1) = r1
      r2 <- env.user("ユーザ 二郎")
      (u2, t2) = r2
      key = "U" + UUID.randomUUID().toString.filter(_.isLetterOrDigit).toUpperCase.take(8)
      pid <- env.projects.create(key, "添付", "", agent.id).map(_.toOption.get)
      _ <- env.put(at, s"/api/projects/$pid/helpdesk", HelpdeskSettingsReq(true, false, Nil).asJson)
      _ <- List(u1, u2).traverse_(u =>
        env.put(at, s"/api/projects/$pid/members", SetMemberReq(u.id, Roles.Requester).asJson)
      )
      up <- env.upload(t1, s"/api/help/projects/$pid/uploads", "画面.png", MediaType.image.png, png)
      _ = assertEquals(up._1, Status.Created)
      url = up._2.hcursor.get[String]("url").toOption.get
      pidUp = up._2.hcursor.get[UUID]("id").toOption.get
      _ = assertEquals(url, s"/api/help/uploads/$pidUp")
      _ <- env.get(t1, url).map(r => assertEquals(r._1, Status.Ok, "置いた本人は見られる"))
      _ <- env.get(t2, url).map(r => assertEquals(r._1, Status.NotFound, "ほかの人には見えない"))
      // ほかの人の一時置き場の URL を貼っても、その人の問い合わせの添付にはならない
      steal <- env.post(t2, s"/api/help/projects/$pid/tasks", HelpRequestReq("横取り", Some(imgDoc(url))).asJson)
      sk = steal._2.hcursor.get[String]("key").toOption.get
      _ <- env.get(t2, s"/api/help/tasks/$sk").map(r =>
        assertEquals(r._2.hcursor.downField("attachments").as[List[Json]].toOption.map(_.size), Some(0))
      )
      // 送信すると添付になり、内容の画像は添付の URL になる
      cr <- env.post(t1, s"/api/help/projects/$pid/tasks", HelpRequestReq("画面が崩れる", Some(imgDoc(url))).asJson)
      _ = assertEquals(cr._1, Status.Created)
      k = cr._2.hcursor.get[String]("key").toOption.get
      det <- env.get(t1, s"/api/help/tasks/$k").map(_._2.as[HelpTaskDetailDto].toOption.get)
      _ = assertEquals(det.attachments.map(_.id), List(pidUp))
      _ = assert(det.descriptionHtml.contains(s"/api/help/attachments/$pidUp"), det.descriptionHtml)
      _ <- env.get(t1, s"/api/help/attachments/$pidUp").map(r => assertEquals(r._1, Status.Ok))
      _ <- env.get(t1, url).map(r => assertEquals(r._1, Status.NotFound, "一時置き場からは消える"))
      t <- env.tasks.coreByKey(k).map(_.get)
      _ = assert(t.description.exists(_.noSpaces.contains(s"/api/attachments/$pidUp")), "エージェントの画面では添付の URL")
      _ <- env.get(at, s"/api/attachments/$pidUp").map(r => assertEquals(r._1, Status.Ok))
      _ <- env.get(t2, s"/api/help/attachments/$pidUp").map(r =>
        assertEquals(r._1, Status.NotFound, "見えない問い合わせの添付は見えない")
      )
    } yield ()
  }

  withEnv("問い合わせとして作ったタスクと、エージェントが自分で作ったタスクを見分けられる") { env =>
    for {
      a <- env.user("エージェント")
      (agent, at) = a
      r <- env.user("ユーザ")
      (req, rt) = r
      key = "Q" + UUID.randomUUID().toString.filter(_.isLetterOrDigit).toUpperCase.take(8)
      pid <- env.projects.create(key, "ヘルプデスク", "", agent.id).map(_.toOption.get)
      _ <- env.put(at, s"/api/projects/$pid/helpdesk", HelpdeskSettingsReq(true, true, Nil).asJson)
      _ <- env.put(at, s"/api/projects/$pid/members", SetMemberReq(req.id, Roles.Requester).asJson)
      inq <- env.post(rt, s"/api/help/projects/$pid/tasks", HelpRequestReq("プリンタが動かない", None).asJson)
      _ = assertEquals(inq._1, Status.Created)
      inqKey = inq._2.hcursor.get[String]("key").toOption.get
      own <- env.post(at, s"/api/projects/$pid/tasks", CreateTaskReq("サーバーの更新").asJson)
      _ = assertEquals(own._2.hcursor.get[Boolean]("inquiry").toOption, Some(false))
      ownKey = own._2.hcursor.get[String]("key").toOption.get
      // ボード・バックログ・タスクの詳細で印が分かる
      board <- env.get(at, s"/api/projects/$pid/board").map(_._2.as[BoardDto].toOption.get)
      _ = assertEquals(board.tasks.map(t => t.key -> t.inquiry).toMap, Map(inqKey -> true, ownKey -> false))
      backlog <- env.get(at, s"/api/projects/$pid/backlog").map(_._2.as[BacklogDto].toOption.get)
      _ = assertEquals(backlog.tasks.filter(_.inquiry).map(_.key), List(inqKey))
      // 検索の is:inquiry・is:agent
      find = (q: String) =>
        env.get(at, s"/api/search?q=${java.net.URLEncoder.encode(s"project:$key $q", "UTF-8")}").map(
          _._2.as[SearchResultDto].toOption.get.hits.map(_.task.key).toSet
        )
      _ <- find("is:inquiry").map(assertEquals(_, Set(inqKey)))
      _ <- find("is:問い合わせ").map(assertEquals(_, Set(inqKey)))
      _ <- find("is:agent").map(assertEquals(_, Set(ownKey)))
      _ <- find("-is:inquiry").map(assertEquals(_, Set(ownKey)))
    } yield ()
  }
  withEnv("メンション: \"ユーザ\"は問い合わせを見られる人だけ（設定でエージェントも）、エージェントは見られる\"ユーザ\"をメンションできる") { env =>
    def mentionDoc(ids: UUID*): Json = Json.obj(
      "type" -> "doc".asJson,
      "content" -> Json.arr(Json.obj(
        "type" -> "paragraph".asJson,
        "content" -> Json.arr(ids.map(id =>
          Json.obj("type" -> "mention".asJson, "attrs" -> Json.obj("id" -> id.toString.asJson, "label" -> "x".asJson))
        )*)
      ))
    )
    def mentions(u: UUID, pid: UUID) =
      env.activity.list(u, Nil, unreadOnly = false, List(pid), None, 50).map(_.items.count(_.kind ==
        NotificationKind.Mention))
    def options(t: String, key: String, q: String = "") =
      env.get(t, s"/api/help/tasks/$key/mention-options${if q.isEmpty then "" else s"?q=$q"}")
        .map(_._2.as[List[MentionOptionDto]].toOption.get)
    val tag = UUID.randomUUID().toString.filter(_.isLetterOrDigit).take(8)
    for {
      a <- env.user("エージェント")
      (agent, at) = a
      r1 <- env.user("一郎")
      (u1, t1) = r1
      r2 <- env.user("二郎", Some(s"jiro.$tag@example.com"))
      (u2, t2) = r2
      r3 <- env.user("三郎", Some(s"saburo.$tag@example.com"))
      (u3, _) = r3
      key = "M" + UUID.randomUUID().toString.filter(_.isLetterOrDigit).toUpperCase.take(8)
      pid <- env.projects.create(key, "メンション", "", agent.id).map(_.toOption.get)
      _ <- env.put(at, s"/api/projects/$pid/helpdesk", HelpdeskSettingsReq(true, false, Nil).asJson)
      _ <- List(u1, u2, u3).traverse_(u =>
        env.put(at, s"/api/projects/$pid/members", SetMemberReq(u.id, Roles.Requester).asJson)
      )
      g <- env.post(at, s"/api/projects/$pid/requester-groups", RequesterGroupReq("総務", None).asJson)
        .map(_._2.hcursor.get[UUID]("id").toOption.get)
      _ <- List(u1, u2, u3).traverse_(u =>
        env.put(at, s"/api/projects/$pid/requester-groups/$g/members", GroupMemberReq(u.id).asJson)
      )
      cr <-
        env.post(t1, s"/api/help/projects/$pid/tasks", HelpRequestReq("二郎にも", None, userIds = Some(List(u2.id))).asJson)
      ck = cr._2.hcursor.get[String]("key").toOption.get
      // "ユーザ"の候補: 見られる人だけ（自分と、見られない三郎・エージェントは出さない）
      _ <- options(t1, ck).map(o => assertEquals(o.map(x => x.id -> x.agent), List(u2.id -> false)))
      _ <- options(t2, ck).map(o => assertEquals(o.map(_.id), List(u1.id)))
      // 名前だけでなく、メールアドレスの一部でも絞れる（見られない三郎は、メールアドレスが合っても出さない）
      _ <- options(t1, ck, s"jiro.$tag").map(o => assertEquals(o.map(_.id), List(u2.id)))
      _ <- options(t1, ck, s"saburo.$tag").map(o => assertEquals(o, Nil))
      _ <- options(t1, ck, "%25").map(o => assertEquals(o, Nil, "% は文字として扱う"))
      c1 <- env.post(t1, s"/api/help/tasks/$ck/comments", CommentReq(mentionDoc(u2.id, u3.id, agent.id)).asJson)
      _ = assertEquals(c1._1, Status.Created)
      _ <- mentions(u2.id, pid).map(assertEquals(_, 1))
      _ <- mentions(u3.id, pid).map(assertEquals(_, 0, "見られない人には届かない"))
      _ <- mentions(agent.id, pid).map(assertEquals(_, 0, "許していなければエージェントには届かない"))
      // 設定でエージェントも許す
      _ <- env.put(
        at,
        s"/api/projects/$pid/helpdesk",
        HelpdeskSettingsReq(true, false, Nil, mentionAgents = Some(true)).asJson
      )
      _ <- env.get(at, s"/api/projects/$pid/helpdesk").map(r =>
        assertEquals(r._2.hcursor.get[Boolean]("mentionAgents").toOption, Some(true))
      )
      _ <- options(t1, ck).map(o => assert(o.exists(x => x.id == agent.id && x.agent), o))
      _ <- env.post(t1, s"/api/help/tasks/$ck/comments", CommentReq(mentionDoc(agent.id)).asJson)
      _ <- mentions(agent.id, pid).map(assertEquals(_, 1))
      // エージェントの画面: そのタスクを見られる"ユーザ"を候補にでき、メンションが届く
      vs <- env.get(at, s"/api/tasks/$ck/viewers").map(_._2.as[List[UserBrief]].toOption.get)
      _ = assertEquals(vs.map(_.id).toSet, Set(u1.id, u2.id))
      _ <- env.get(at, s"/api/tasks/$ck/viewers?q=JIRO.$tag").map(r =>
        assertEquals(r._2.as[List[UserBrief]].toOption.get.map(_.id), List(u2.id), "大文字・小文字を問わない")
      )
      _ <- env.get(at, s"/api/projects/$pid/audience?q=${agent.email.getOrElse("").takeWhile(_ != '@')}").map(r =>
        assertEquals(r._2.as[List[UserBrief]].toOption.get.map(_.id), List(agent.id))
      )
      _ <- env.post(at, s"/api/tasks/$ck/comments", CommentReq(mentionDoc(u2.id, u3.id)).asJson).map(r =>
        assertEquals(r._1, Status.Created)
      )
      _ <- mentions(u2.id, pid).map(assertEquals(_, 2))
      _ <- mentions(u3.id, pid).map(assertEquals(_, 0))
      _ <- env.get(t1, s"/api/tasks/$ck/viewers").map(r => assertNotEquals(r._1, Status.Ok, "\"ユーザ\"は使えない"))
    } yield ()
  }

  withEnv("問い合わせを作るときのメンション: 候補は同じグループの人（設定でエージェントも）、通知は共有して見られる人と許されたエージェントだけ") { env =>
    def mentionDoc(ids: UUID*): Json = Json.obj(
      "type" -> "doc".asJson,
      "content" -> Json.arr(Json.obj(
        "type" -> "paragraph".asJson,
        "content" -> Json.arr(ids.map(id =>
          Json.obj("type" -> "mention".asJson, "attrs" -> Json.obj("id" -> id.toString.asJson, "label" -> "x".asJson))
        )*)
      ))
    )
    def mentions(u: UUID, pid: UUID) =
      env.activity.list(u, Nil, unreadOnly = false, List(pid), None, 50).map(_.items.count(_.kind ==
        NotificationKind.Mention))
    val tag = UUID.randomUUID().toString.filter(_.isLetterOrDigit).take(8)
    for {
      a <- env.user("エージェント")
      (agent, at) = a
      r1 <- env.user("一郎")
      (u1, t1) = r1
      r2 <- env.user("二郎", Some(s"jiro.$tag@example.com"))
      (u2, _) = r2
      r3 <- env.user("三郎")
      (u3, _) = r3
      key = "C" + UUID.randomUUID().toString.filter(_.isLetterOrDigit).toUpperCase.take(8)
      pid <- env.projects.create(key, "作成のメンション", "", agent.id).map(_.toOption.get)
      _ <- env.put(at, s"/api/projects/$pid/helpdesk", HelpdeskSettingsReq(true, false, Nil).asJson)
      _ <- List(u1, u2, u3).traverse_(u =>
        env.put(at, s"/api/projects/$pid/members", SetMemberReq(u.id, Roles.Requester).asJson)
      )
      g <- env.post(at, s"/api/projects/$pid/requester-groups", RequesterGroupReq("総務", None).asJson)
        .map(_._2.hcursor.get[UUID]("id").toOption.get)
      _ <- List(u1, u2, u3).traverse_(u =>
        env.put(at, s"/api/projects/$pid/requester-groups/$g/members", GroupMemberReq(u.id).asJson)
      )
      opts = (q: String) =>
        env.get(t1, s"/api/help/projects/$pid/mention-options${if q.isEmpty then "" else s"?q=$q"}")
          .map(_._2.as[List[MentionOptionDto]].toOption.get)
      _ <- opts("").map(o => assertEquals(o.map(x => x.id -> x.agent).toSet, Set(u2.id -> false, u3.id -> false)))
      _ <- opts(s"jiro.$tag").map(o => assertEquals(o.map(_.id), List(u2.id)))
      // 二郎にだけ共有して作る: 二郎には届き、共有していない三郎と、許していないエージェントには届かない
      c1 <- env.post(
        t1,
        s"/api/help/projects/$pid/tasks",
        HelpRequestReq("作成", Some(mentionDoc(u2.id, u3.id, agent.id)), userIds = Some(List(u2.id))).asJson
      )
      _ = assertEquals(c1._1, Status.Created)
      _ <- mentions(u2.id, pid).map(assertEquals(_, 1))
      _ <- mentions(u3.id, pid).map(assertEquals(_, 0, "共有していない人には届かない"))
      _ <- mentions(agent.id, pid).map(assertEquals(_, 0, "許していなければエージェントには届かない"))
      // 設定でエージェントも許す
      _ <- env.put(
        at,
        s"/api/projects/$pid/helpdesk",
        HelpdeskSettingsReq(true, false, Nil, mentionAgents = Some(true)).asJson
      )
      _ <- opts("").map(o => assert(o.exists(x => x.id == agent.id && x.agent), o))
      _ <- env.post(t1, s"/api/help/projects/$pid/tasks", HelpRequestReq("作成2", Some(mentionDoc(agent.id))).asJson)
      _ <- mentions(agent.id, pid).map(assertEquals(_, 1))
    } yield ()
  }

  withEnv("窓口をまたぐ検索: \"ユーザ\"は参加しているすべての窓口の自分に見えるもの、エージェントの窓口はすべて") { env =>
    def keys(t: String, q: String) =
      env.get(t, s"/api/help/search?q=${java.net.URLEncoder.encode(q, "UTF-8")}")
        .map(_._2.as[HelpSearchResultDto].toOption.get.hits.map(_.task.key).toSet)
    def keyOf(r: (Status, Json)) = r._2.hcursor.get[String]("key").toOption.get
    val word = "横断" + UUID.randomUUID().toString.filter(_.isLetter).take(6)
    for {
      a <- env.user("窓口1 の担当")
      (a1, at1) = a
      b <- env.user("窓口2 の担当")
      (a2, at2) = b
      r1 <- env.user("一郎")
      (u1, t1) = r1
      r2 <- env.user("二郎")
      (u2, t2) = r2
      k1 = "X" + UUID.randomUUID().toString.filter(_.isLetterOrDigit).toUpperCase.take(8)
      k2 = "Y" + UUID.randomUUID().toString.filter(_.isLetterOrDigit).toUpperCase.take(8)
      p1 <- env.projects.create(k1, "窓口1", "", a1.id).map(_.toOption.get)
      p2 <- env.projects.create(k2, "窓口2", "", a2.id).map(_.toOption.get)
      _ <- env.put(at1, s"/api/projects/$p1/helpdesk", HelpdeskSettingsReq(true, false, Nil).asJson)
      _ <- env.put(at2, s"/api/projects/$p2/helpdesk", HelpdeskSettingsReq(true, false, Nil).asJson)
      _ <- List(u1, u2).traverse_(u =>
        env.put(at1, s"/api/projects/$p1/members", SetMemberReq(u.id, Roles.Requester).asJson)
      )
      _ <- List(u1, a1).traverse_(u =>
        env.put(at2, s"/api/projects/$p2/members", SetMemberReq(u.id, Roles.Requester).asJson)
      )
      x1 <- env.post(t1, s"/api/help/projects/$p1/tasks", HelpRequestReq(s"$word 一郎の1", None).asJson).map(keyOf)
      x2 <- env.post(t1, s"/api/help/projects/$p2/tasks", HelpRequestReq(s"$word 一郎の2", None).asJson).map(keyOf)
      y1 <- env.post(t2, s"/api/help/projects/$p1/tasks", HelpRequestReq(s"$word 二郎の", None).asJson).map(keyOf)
      // 一郎: 2 つの窓口の自分のものだけ（二郎のものは見えない）
      _ <- keys(t1, word).map(assertEquals(_, Set(x1, x2)))
      // 窓口を絞る（キーでも名前でも. 小文字のキーも）
      _ <- keys(t1, s"$word project:$k2").map(assertEquals(_, Set(x2)))
      _ <- keys(t1, s"$word project:${k1.toLowerCase},窓口2").map(assertEquals(_, Set(x1, x2)))
      // 窓口1 の担当: エージェントの窓口1 はすべて、"ユーザ"として入っている窓口2 は自分に見えるもの（無い）だけ
      _ <- keys(at1, word).map(assertEquals(_, Set(x1, y1)))
      // 二郎: 自分のものだけ
      _ <- keys(t2, word).map(assertEquals(_, Set(y1)))
    } yield ()
  }
}
