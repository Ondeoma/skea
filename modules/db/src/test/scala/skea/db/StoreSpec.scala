package skea.db

import cats.effect.*
import cats.syntax.all.*
import doobie.implicits.*
import skea.core.*
import skea.shared.*

import java.time.LocalDate
import java.util.UUID

/** DB を使うテスト。TEST_DATABASE_URL がなければ飛ばす（例: jdbc:postgresql://localhost:54339/skea_test）。 */
class StoreSpec extends sbirds.testkit.DbSuite("skea") {

  /** ストアをそろえて渡すテスト（DB がなければ飛ばす）。 */
  private def withStores(name: String)(body: (UserStore, ProjectStore, TaskStore, SearchStore) => IO[Unit]): Unit =
    withDb(name) { xa =>
      val tasks = new TaskStore(xa)
      body(new UserStore(xa), new ProjectStore(xa), tasks, new SearchStore(xa, tasks))
    }

  /** 毎回違うキーのプロジェクトを作る。 */
  private def project(users: UserStore, projects: ProjectStore): IO[(User, UUID)] =
    for {
      u <- users.upsert(s"test:${UUID.randomUUID()}", "テスト 太郎", None, None)
      key = "T" + UUID.randomUUID().toString.filter(_.isLetterOrDigit).toUpperCase.take(8)
      pid <- projects.create(key, "テスト", "", u.id).map(_.toOption.get)
    } yield (u, pid)

  withStores("タスクの作成（採番・既定のステータス）と更新・楽観ロック") {
    (users, projects, tasks, _) =>
      for {
        up <- project(users, projects)
        (u, pid) = up
        t1 <- tasks.create(pid, CreateTaskReq("一つ目"), "", Some(u.id), None, None).map(_.toOption.get)
        t2 <- tasks.create(pid, CreateTaskReq("二つ目"), "", Some(u.id), None, None).map(_.toOption.get)
        sts <- projects.statuses(pid)
        _ = assertEquals(t2.number, t1.number + 1)
        _ = assertEquals(sts.find(_.id == t1.statusId).map(_.category), Some(StatusCategory.Todo))
        done = sts.find(_.category == StatusCategory.Done).get
        r <- tasks.update(
          t1.id,
          TaskChanges(
            statusId = Some(done.id),
            dueDate = Some(Some(LocalDate.of(2026, 12, 1))),
            expectedVersion = Some(1)
          )
        )
        _ = assertEquals(r.map(_.changes.map(_.field).toSet), Right(Set("statusId", "dueDate")))
        _ = assert(r.toOption.get.after.resolvedAt.isDefined)
        stale <- tasks.update(t1.id, TaskChanges(title = Some("古い版から"), expectedVersion = Some(1)))
        _ = assert(stale.left.exists(_.status == 409), stale)
        bad <- tasks.update(t1.id, TaskChanges(startDate = Some(Some(LocalDate.of(2026, 12, 5)))))
        _ = assert(bad.isLeft, "開始日が期日より後なら拒否する")
      } yield ()
  }

  withStores("親子の循環と依存関係の循環を拒否する") {
    (users, projects, tasks, _) =>
      for {
        up <- project(users, projects)
        (u, pid) = up
        a <- tasks.create(pid, CreateTaskReq("A"), "", Some(u.id), None, None).map(_.toOption.get)
        b <-
          tasks.create(pid, CreateTaskReq("B", parentId = Some(a.id)), "", Some(u.id), None, None).map(_.toOption.get)
        cyc <- tasks.update(a.id, TaskChanges(parentId = Some(Some(b.id))))
        _ = assert(cyc.isLeft, "子孫を親にはできない")
        d1 <- tasks.addDependency(a.id, b.id, "fs")
        d2 <- tasks.addDependency(b.id, a.id, "fs")
        _ = assert(d1.isRight)
        _ = assert(d2.isLeft, "依存関係の循環は拒否する")
      } yield ()
  }

  withStores("並び順の移動（前後の間に入る）") {
    (users, projects, tasks, _) =>
      for {
        up <- project(users, projects)
        (u, pid) = up
        ts <- List("1", "2", "3").traverseIO(n =>
          tasks.create(pid, CreateTaskReq(n), "", Some(u.id), None, None).map(_.toOption.get)
        )
        _ <- tasks.move(ts(2).id, MoveTaskReq(None, None, None, Some(ts(0).id), Some(ts(1).id)))
        order <- tasks.backlog(pid).map(_.map(_.title))
        _ = assertEquals(order, List("1", "3", "2"))
      } yield ()
  }

  withStores("日本語の検索（かなの揺れ・入力ミス・絞り込み）") {
    (users, projects, tasks, search) =>
      for {
        up <- project(users, projects)
        (u, pid) = up
        _ <- tasks.create(pid, CreateTaskReq("ログイン画面のバグ"), "パスワードでエラー", Some(u.id), None, None)
        _ <- tasks.create(pid, CreateTaskReq("デザインの確認"), "", Some(u.id), None, None)
        ctx = search.Ctx(u.id, List(pid), LocalDate.of(2026, 11, 15), "Asia/Tokyo")
        q = (s: String) => search.search(SearchQuery.parse(s).toOption.get, ctx, 50, 0).map(_.toOption.get)
        r1 <- q("ろぐいん")
        _ = assertEquals(r1.hits.map(_.task.title), List("ログイン画面のバグ"))
        r2 <- q("デザイソ")
        _ = assertEquals(r2.hits.map(h => (h.task.title, h.fuzzy)), List(("デザインの確認", true)))
        r3 <- q("assignee:none is:open order:-key")
        _ = assertEquals(r3.hits.map(_.task.title), List("デザインの確認", "ログイン画面のバグ"))
        r4 <- q("ぱすわーど")
        _ = assertEquals(r4.hits.size, 1)
      } yield ()
  }

  extension [A](as: List[A]) {
    private def traverseIO[B](f: A => IO[B]): IO[List[B]] =
      as.foldLeft(IO.pure(List.empty[B]))((acc, a) => acc.flatMap(l => f(a).map(l :+ _)))
  }

  withStores("IdP の利用者を先に登録すると候補に出て、ログインしたときに同じ利用者になる") {
    (users, _, _, _) =>
      val sub = s"test:${UUID.randomUUID()}"
      val name = s"先に登録${UUID.randomUUID().toString.take(8)}"
      for {
        _ <- users.preRegister(sbirds.auth.IdpUser(sub, name, Some("pre@example.com")))
        _ <- users.preRegister(sbirds.auth.IdpUser(sub, "別の名前", None)) // すでにあれば何もしない
        found <- users.list(Some(name), includeDisabled = false)
        _ = assertEquals(found.map(u => (u.name, u.email)), List((name, Some("pre@example.com"))))
        u <- users.upsert(sub, name, Some("pre@example.com"), None)
        _ = assertEquals(u.id, found.head.id)
      } yield ()
  }

  withStores("利用者の候補: 全角・半角、英字の大小、カタカナ・ひらがなの違いを問わずに絞り込める") {
    (users, _, _, _) =>
      val tag = UUID.randomUUID().toString.filter(_.isLetter).take(6).toUpperCase
      val name = s"表記 タロウ $tag"
      for {
        u <- users.upsert(s"test:${UUID.randomUUID()}", name, Some(s"fold-$tag@Example.com"), None)
        hits = (q: String) => users.list(Some(q), includeDisabled = false).map(_.exists(_.id == u.id))
        _ <- List("たろう", "ﾀﾛｳ", "タロウ", tag.toLowerCase, tag.map(c => (c + 0xfee0).toChar)).traverseIO(q =>
          hits(q).map(ok => assert(ok, q))
        )
        _ <- hits("じろう").map(ok => assert(!ok))
      } yield ()
  }

  withStores("コメントの下書き（ユーザー＋タスクごと）・マイルストーン・アイコン") {
    (users, projects, tasks, _) =>
      for {
        up <- project(users, projects)
        (u, pid) = up
        other <- users.upsert(s"test:${UUID.randomUUID()}", "別の 人", None, None)
        t <- tasks.create(pid, CreateTaskReq("下書きの確認"), "", Some(u.id), None, None).map(_.toOption.get)
        doc = RichText.fromPlain("書きかけ")
        _ <- tasks.saveDraft(u.id, t.id, doc)
        _ <- tasks.saveDraft(u.id, t.id, RichText.fromPlain("書きかけ（続き）"))
        mine <- tasks.draft(u.id, t.id)
        theirs <- tasks.draft(other.id, t.id)
        _ = assertEquals(mine.map(d => RichText.toPlain(d.body)), Some("書きかけ（続き）"))
        _ = assertEquals(theirs, None)
        _ <- tasks.deleteDraft(u.id, t.id)
        gone <- tasks.draft(u.id, t.id)
        _ = assertEquals(gone, None)
        m <- projects.createMilestone(pid, "リリース", LocalDate.of(2026, 12, 24), "#2563eb")
        g <- tasks.gantt(pid, includeDone = false)
        _ = assertEquals(g.milestones.map(x => (x.name, x.date)), List(("リリース", "2026-12-24")))
        ok <- projects.updateMilestone(pid, m.id, "v1.0", LocalDate.of(2026, 12, 25), "#2563eb")
        del <- projects.deleteMilestone(pid, m.id)
        _ = assert(ok && del)
        old <- users.setAvatar(u.id, Some("avatars/a"), Some("/api/users/x/avatar?v=1"))
        _ = assertEquals(old, None)
        again <- users.upsert(u.sub, u.name, None, Some("https://idp.example/pic.png"))
        _ = assertEquals(again.avatarUrl, Some("/api/users/x/avatar?v=1"), "登録したアイコンは IdP の画像で上書きしない")
        prev <- users.setAvatar(u.id, None, None)
        _ = assertEquals(prev, Some("avatars/a"))
      } yield ()
  }

  withStores("コメントのリアクションと、テンプレート") {
    (users, projects, tasks, _) =>
      for {
        up <- project(users, projects)
        (u, pid) = up
        t <- tasks.create(pid, CreateTaskReq("返信の確認"), "", Some(u.id), None, None).map(_.toOption.get)
        c1 <- tasks.addComment(t.id, Some(u.id), RichText.fromPlain("元"), "元", "web")
        _ <- tasks.react(c1.id, u.id, "👍", on = true)
        _ <- tasks.react(c1.id, u.id, "👍", on = true)
        _ <- tasks.react(c1.id, u.id, "🎉", on = true)
        cs <- tasks.comments(t.id)
        _ = assertEquals(
          cs.find(_.id == c1.id).map(_.reactions.map(r => (r.emoji, r.users.size))),
          Some(List(("👍", 1), ("🎉", 1)))
        )
        _ <- tasks.react(c1.id, u.id, "👍", on = false)
        after <- tasks.comment(c1.id)
        _ = assertEquals(after.map(_.reactions.map(_.emoji)), Some(List("🎉")))
        // 優先度と種類（作成時の指定・更新・検索）
        pt <- tasks.create(
          pid,
          CreateTaskReq("優先度の確認", priority = Some("high"), taskType = Some("bug")),
          "",
          Some(u.id),
          None,
          None
        ).map(_.toOption.get)
        _ = assertEquals((pt.priority, pt.taskType), ("high", "bug"))
        upd <- tasks.update(pt.id, TaskChanges(priority = Some("lowest")))
        _ = assertEquals(upd.map(_.changes.map(_.field)), Right(List("priority")))
        store = new TemplateStore(xaFixture())
        id <- store.createTemplate(
          TemplateOwner.Project(pid),
          TemplateReq("定例", "定例 {{date}}", subtasks = List("議事録", " ")),
          u.id
        ).map(_.toOption.get)
        dup <- store.createTemplate(TemplateOwner.Project(pid), TemplateReq("定例", "別"), u.id)
        _ = assert(dup.isLeft, "同じ名前は作れない")
        tpl <- store.template(id)
        _ = assertEquals(tpl.map(_._1.subtasks), Some(List("議事録")))
        _ <- store.createRecurring(
          pid,
          RecurringReq(id, "weekly", Some(1), None, false, true, None),
          LocalDate.of(2026, 11, 16),
          u.id
        )
        due <- store.dueRecurring(LocalDate.of(2026, 11, 16))
        mine = due.filter(_.projectId == pid)
        _ = assertEquals(mine.size, 1)
        ok <- store.markRun(mine.head.id, LocalDate.of(2026, 11, 16), LocalDate.of(2026, 11, 23), Some("X-1"))
        again <- store.markRun(mine.head.id, LocalDate.of(2026, 11, 16), LocalDate.of(2026, 11, 23), Some("X-1"))
        _ = assert(ok && !again, "同じ回は1度だけ進める")
        // 個人のテンプレート（プロジェクトの値は持たない. 同じ名前でもプロジェクトのものとは別）
        mineId <- store.createTemplate(
          TemplateOwner.User(u.id),
          TemplateReq("定例", "自分用", statusId = Some(pt.statusId), priority = Some("high")),
          u.id
        )
          .map(_.toOption.get)
        mineT <- store.template(mineId)
        _ = assertEquals(
          mineT.map(t => (t._1.personal, t._1.statusId, t._1.priority, t._2)),
          Some((true, None, Some("high"), TemplateOwner.User(u.id)))
        )
        dup2 <- store.createTemplate(TemplateOwner.User(u.id), TemplateReq("定例", "別"), u.id)
        _ = assert(dup2.isLeft, "個人でも同じ名前は作れない")
        ps <- store.personalTemplates(u.id)
        _ = assertEquals(ps.map(_.id), List(mineId))
      } yield ()
  }

  withStores("OAuth: 認可コードは一度だけ・期限内だけ使え、許可し直すと前のキーを失効させる") {
    (users, projects, _, _) =>
      for {
        up <- project(users, projects)
        (u, _) = up
        store = new OAuthStore(xaFixture())
        code = OAuthCode("skiwi", "https://w.example/cb", u.id, "challenge", "read")
        h1 = java.util.UUID.randomUUID().toString.getBytes
        h2 = java.util.UUID.randomUUID().toString.getBytes
        _ <- store.createCode(h1, code, java.time.Instant.now().plusSeconds(60))
        _ <- store.createCode(h2, code, java.time.Instant.now().minusSeconds(1))
        first <- store.consumeCode(h1)
        again <- store.consumeCode(h1)
        expired <- store.consumeCode(h2)
        _ = assertEquals((first.map(_.userId), again, expired), (Some(u.id), None, None))
        r1 = java.util.UUID.randomUUID().toString.getBytes
        r2 = java.util.UUID.randomUUID().toString.getBytes
        k1 <- store.replaceKey(u.id, "skiwi", "skiwi 連携", "skea_aaaaaa", r1, List("read"))
        k2 <- store.replaceKey(u.id, "skiwi", "skiwi 連携", "skea_bbbbbb", r2, List("read"))
        keys <- users.keys(u.id)
        _ = assertEquals(keys.map(_.id), List(k2), "許可し直すと前のキーは失効する")
        _ <- store.revokeKey(r2, "other-client")
        still <- users.keys(u.id)
        _ = assertEquals(still.size, 1, "ほかのクライアントからは失効できない")
        _ <- store.revokeKey(r2, "skiwi")
        none <- users.keys(u.id)
        _ = assert(none.isEmpty && k1 != k2)
      } yield ()
  }

  withStores("ヘルプデスク: グループの階層と共有、\"ユーザ\"に見えるタスク、内部コメント") {
    (users, projects, tasks, _) =>
      {
        val help = new HelpStore(xaFixture())
        def requester(name: String, pid: UUID) =
          users.upsert(s"test:${UUID.randomUUID()}", name, None, None).flatTap(u =>
            projects.setMember(pid, u.id, Role.Requester)
          )
        for {
          up <- project(users, projects)
          (agent, pid) = up
          _ <- help.updateSettings(
            pid,
            HelpdeskSettingsReq(helpdesk = true, guestSignup = true, guestDomains = List("@Example.com"))
          )
          p <- help.project(pid).map(_.get)
          _ = assert(p.acceptsGuests && p.domainAllowed(Some("a@example.com")) &&
            !p.domainAllowed(Some("a@other.jp")) && !p.domainAllowed(None))
          r1 <- requester("経理 一郎", pid)
          r2 <- requester("営業 二郎", pid)
          r3 <- requester("どこにも 三郎", pid)
          parent <- help.createGroup(pid, RequesterGroupReq("A社", None)).map(_.toOption.get)
          child <- help.createGroup(pid, RequesterGroupReq("A社 経理部", Some(parent))).map(_.toOption.get)
          sales <- help.createGroup(pid, RequesterGroupReq("A社 営業部", Some(parent))).map(_.toOption.get)
          cyc <- help.updateGroup(pid, parent, RequesterGroupReq("A社", Some(child)))
          _ = assert(cyc.isLeft, "子孫を親にはできない")
          dup <- help.createGroup(pid, RequesterGroupReq("A社", None))
          _ = assert(dup.left.exists(_.status == 409))
          _ <- help.addGroupMember(pid, child, r1.id).map(r => assert(r.isRight))
          _ <- help.addGroupMember(pid, sales, r2.id).map(r => assert(r.isRight))
          notReq <- help.addGroupMember(pid, child, agent.id)
          _ = assert(notReq.isLeft, "エージェントは\"ユーザ\"のグループに入れない")
          // r1 の問い合わせ・共有していないタスク・親（A社）に共有したタスク・子（経理部）に共有したタスク
          own <- tasks.create(pid, CreateTaskReq("経理の問い合わせ"), "", Some(r1.id), None, None).map(_.toOption.get)
          hidden <- tasks.create(pid, CreateTaskReq("社内の作業"), "", Some(agent.id), None, None).map(_.toOption.get)
          toA <- tasks.create(pid, CreateTaskReq("A社へのお知らせ"), "", Some(agent.id), None, None).map(_.toOption.get)
          toAcc <- tasks.create(pid, CreateTaskReq("経理部だけへ"), "", Some(agent.id), None, None).map(_.toOption.get)
          addedA <- help.setShares(toA.id, pid, List(parent), Nil, agent.id)
          _ = assertEquals(addedA, Right(Set(r1.id, r2.id)), "親に共有すると子のグループのメンバーにも見える")
          addedC <- help.setShares(toAcc.id, pid, List(child), List(r3.id), agent.id)
          _ = assertEquals(addedC, Right(Set(r1.id, r3.id)))
          again <- help.setShares(toAcc.id, pid, List(child), List(r3.id), agent.id)
          _ = assertEquals(again, Right(Set.empty[UUID]), "共有先が変わらなければ新しく見える人はいない")
          v1 <- help.visibleTasks(pid, r1.id, done = true).map(_.map(_.key).toSet)
          _ = assertEquals(v1, Set(own.key, toA.key, toAcc.key))
          v2 <- help.visibleTasks(pid, r2.id, done = true).map(_.map(_.key).toSet)
          _ = assertEquals(v2, Set(toA.key), "子（営業部）への共有は兄弟や子のものを見せない")
          v3 <- help.visibleTasks(pid, r3.id, done = true).map(_.map(_.key).toSet)
          _ = assertEquals(v3, Set(toAcc.key))
          _ <- help.canSee(hidden.id, r1.id).map(b => assert(!b))
          _ <- help.canSee(own.id, r2.id).map(b => assert(!b))
          mine <- help.visibleTasks(pid, r1.id, done = true).map(_.find(_.key == own.key).map(_.mine))
          _ = assertEquals(mine, Some(true))
          // 内部コメントは"ユーザ"向けの一覧に出さない
          _ <- tasks.addComment(own.id, Some(agent.id), RichText.fromPlain("内部"), "内部", "web", internal = true)
          _ <- tasks.addComment(own.id, Some(agent.id), RichText.fromPlain("回答"), "回答", "web")
          all <- tasks.comments(own.id)
          pub <- tasks.comments(own.id, withInternal = false)
          _ = assertEquals(all.map(_.internal), List(true, false))
          _ = assertEquals(pub.map(_.html.contains("回答")), List(true))
          // "ユーザ"は見えるプロジェクト（エージェント）には含めない
          s1 <- users.withGroups(r1.id).map(_.get)
          sess = AuthSession(s1._1, s1._2, isAdmin = false)
          vis <- projects.visible(sess)
          mem <- projects.memberships(sess)
          _ = assert(!vis.contains(pid) && mem.get(pid).contains(Role.Requester))
          aud <- projects.audience(pid, Set.empty)
          _ = assert(!aud.exists(_.id == r1.id), "担当者・メンションの候補に\"ユーザ\"を出さない")
          // グループを消すと子も消え、共有も外れる
          _ <- help.deleteGroup(pid, parent)
          gs <- help.groups(pid)
          _ = assert(gs.isEmpty)
          _ <- help.canSee(toA.id, r1.id).map(b => assert(!b))
        } yield ()
      }
  }

  withStores("カスタム絵文字の数の上限（同時の登録でも超えない・超えている分は消さない）") {
    (users, _, _, _) =>
      val xa = xaFixture()
      val tag = UUID.randomUUID().toString.filter(_.isLetterOrDigit).take(8)
      val count = sql"select count(*) from custom_emoji".query[Long].unique.transact(xa).map(_.toInt)
      val cleanup = sql"delete from custom_emoji where name like ${s"t$tag%"}".update.run.transact(xa).void
      def add(store: EmojiStore, name: String, by: UUID) = store.create(s"t$tag$name", s"emoji/$name", "image/png", by)
      (for {
        u <- users.upsert(s"test:${UUID.randomUUID()}", "絵文字 太郎", None, None)
        n0 <- count
        // 上限まであと 3 件のときに 10 件を同時に登録しても、通るのは 3 件だけ
        limited = new EmojiStore(xa, n0 + 3)
        rs <- (1 to 10).toList.parTraverse(i => add(limited, s"p$i", u.id))
        _ = assertEquals(rs.count(_ == EmojiCreate.Created), 3)
        _ = assertEquals(rs.count(_ == EmojiCreate.TooMany), 7)
        _ <- count.map(n => assertEquals(n, n0 + 3))
        // 同じ名前は上限より先に NameTaken（どれが通るかは同時の登録の順で変わるので、通った名前を使う）
        taken = s"p${rs.indexOf(EmojiCreate.Created) + 1}"
        _ <- add(new EmojiStore(xa), taken, u.id).map(r => assertEquals(r, EmojiCreate.NameTaken))
        // 上限を下げても今ある分は消さず、新しい登録だけ断る
        lowered = new EmojiStore(xa, n0 + 1)
        _ <- add(lowered, "x", u.id).map(r => assertEquals(r, EmojiCreate.TooMany))
        _ <- count.map(n => assertEquals(n, n0 + 3))
        _ <- lowered.list.map(l => assertEquals(l.count(_.name.startsWith(s"t$tag")), 3))
      } yield ()).guarantee(cleanup)
  }
}
