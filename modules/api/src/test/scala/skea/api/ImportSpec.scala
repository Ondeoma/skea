package skea.api

import io.circe.Json
import io.circe.syntax.*
import cats.effect.IO
import org.http4s.*
import org.http4s.headers.{Authorization, `Content-Type`}
import skea.shared.*

import java.util.UUID

/**
 * 取り込み（CSV・Jira）: 説明の中の課題リンクを、取り込んだタスクへのリンクに差し替え、課題どうしのリンクを張る。
 * 後から取り込んだ課題へのリンクも、前に取り込んだタスクの説明で差し替える。DB を使う（ApiDbSuite）。
 */
class ImportSpec extends ApiDbSuite {

  /** Jira の代わり: API トークンが合えば、REST API で添付ファイル 10001 を返す. */
  override protected def jiraApp: HttpApp[IO] = HttpApp[IO] { req =>
    val ok = req.headers.get[Authorization].exists(_.credentials ==
      Authorization(BasicCredentials("me@example.com", "tok")).credentials)
    (ok, req.uri.path.renderString, req.uri.query.params.get("redirect")) match {
      case (false, _, _) => IO.pure(Response[IO](Status.Unauthorized))
      case (true, "/rest/api/3/attachment/content/10001", Some("false")) =>
        IO.pure(Response[IO](Status.Ok).withEntity("png").withContentType(`Content-Type`(MediaType.image.png)))
      case (true, "/rest/api/3/attachment/content/10004", Some("false")) =>
        IO.pure(Response[IO](Status.Ok).withEntity("pdf").withContentType(`Content-Type`(MediaType.application.pdf)))
      // redirect=false がないと、本物は別のホストへ転送し、その先は中身の空の応答になる
      case (true, "/rest/api/3/attachment/content/10001", None) =>
        IO.pure(Response[IO](Status.Ok).withContentType(`Content-Type`(MediaType.text.html)))
      case _ => IO.pure(Response[IO](Status.NotFound))
    }
  }

  /** 文書の中のリンク（文字・行き先）. */
  private def links(doc: Json): List[(String, String)] = {
    def go(n: Json): List[(String, String)] = {
      val c = n.hcursor
      val here = c.downField("marks").focus.flatMap(_.asArray).toList.flatten
        .find(_.hcursor.get[String]("type").contains("link"))
        .flatMap(_.hcursor.downField("attrs").get[String]("href").toOption)
        .map(h => c.get[String]("text").getOrElse("") -> h).toList
      here ++ c.downField("content").focus.flatMap(_.asArray).toList.flatten.flatMap(go)
    }
    go(doc)
  }

  withEnv("Jira の課題リンクを、取り込んだタスクへのリンクに差し替える（後から取り込んだ課題の分も）") { env =>
    val pkey = "I" + UUID.randomUUID().toString.filter(_.isLetter).toUpperCase.take(6)
    val site = "https://example.atlassian.net/browse"
    def detail(t: String, key: String) = env.get(t, s"/api/tasks/$key").map(_._2.as[TaskDetailDto].toOption.get)
    for {
      a <- env.user("取り込み 花子")
      (adm, at) = a
      _ <- env.users.update(adm.id, Some(true), None)
      p <- env.post(at, "/api/projects", CreateProjectReq(pkey, "取り込み", None).asJson)
      _ = assertEquals(p._1, Status.Created)
      pid = p._2.hcursor.get[UUID]("id").toOption.get
      first = List(
        ImportRow(
          "ログイン",
          ref = Some("10001"),
          key = Some("J-1"),
          description = Some(s"先に $site/J-2 を。J-3 と [仕様|$site/J-9] も見る"),
          links = List(ImportLink(LinkKind.Blocks, "J-2"), ImportLink(LinkKind.Relates, "J-3"))
        ),
        // 同じリンクを相手の側からも書いている（Jira の書き出しは両方に出る）
        ImportRow(
          "画面",
          ref = Some("10002"),
          key = Some("J-2"),
          description = Some("J-1 から"),
          links = List(ImportLink(LinkKind.Blocks, "J-1", inward = true))
        )
      )
      // 確認では作らず、相手のいないリンクを知らせる
      dry <- env.post(at, s"/api/projects/$pid/import", ImportReq(first, dryRun = true).asJson)
      _ = assertEquals(dry._1, Status.Ok)
      _ = assertEquals(
        dry._2.as[ImportResultDto].toOption.get.warnings,
        List("1行目: リンクの相手「J-3」は取り込まれていないため、リンクを張りません")
      )
      r1 <- env.post(at, s"/api/projects/$pid/import", ImportReq(first, dryRun = false).asJson)
      res1 = r1._2.as[ImportResultDto].toOption.get
      _ = assertEquals((res1.created, res1.links, res1.rewritten), (2, 1, 2))
      k1 = res1.keys("10001")
      k2 = res1.keys("10002")
      d1 <- detail(at, k1)
      // 取り込まれていない課題の URL はそのまま（Markdown の読み取りで、文中の URL はそのままのリンクになる）
      _ = assertEquals(links(d1.description.get), List(k2 -> s"/tasks/$k2", s"$site/J-9" -> s"$site/J-9"))
      _ = assert(
        d1.descriptionHtml.contains("J-3") && d1.descriptionHtml.contains("[仕様|") &&
          d1.descriptionHtml.contains(s"""href="$site/J-9""""),
        d1.descriptionHtml
      )
      d2 <- detail(at, k2)
      _ = assertEquals(links(d2.description.get), List(k1 -> s"/tasks/$k1"))
      // 両方に書かれたリンクは 1 本
      l1 <- env.get(at, s"/api/tasks/$k1/links").map(_._2.as[List[TaskLinkDto]].toOption.get)
      _ = assertEquals(l1.map(l => (l.kind, l.target.map(_.key))), List((LinkKind.Blocks, Some(k2))))
      l2 <- env.get(at, s"/api/tasks/$k2/links").map(_._2.as[List[TaskLinkDto]].toOption.get)
      _ = assertEquals(l2.map(l => (l.kind, l.target.map(_.key))), List((LinkKind.IsBlockedBy, Some(k1))))
      // 後から J-3 を取り込むと、前に取り込んだ J-1 の説明とリンクもつながる
      r2 <- env.post(
        at,
        s"/api/projects/$pid/import",
        ImportReq(
          List(ImportRow(
            "設計",
            ref = Some("J-3"),
            description = Some(s"[J-1] の後で"),
            links = List(ImportLink(LinkKind.Relates, "J-1", inward = true))
          )),
          dryRun = false
        ).asJson
      )
      res2 = r2._2.as[ImportResultDto].toOption.get
      _ = assertEquals((res2.created, res2.links, res2.rewritten, res2.warnings), (1, 1, 2, Nil))
      k3 = res2.keys("J-3")
      d1b <- detail(at, k1)
      _ = assertEquals(
        links(d1b.description.get),
        List(k2 -> s"/tasks/$k2", k3 -> s"/tasks/$k3", s"$site/J-9" -> s"$site/J-9")
      )
      _ = assert(d1b.descriptionHtml.contains(s"""[仕様|<a href="$site/J-9""""), d1b.descriptionHtml)
      d3 <- detail(at, k3)
      _ = assertEquals(links(d3.description.get), List(k1 -> s"/tasks/$k1"))
      l1b <- env.get(at, s"/api/tasks/$k1/links").map(_._2.as[List[TaskLinkDto]].toOption.get)
      _ = assertEquals(
        l1b.map(l => (l.kind, l.target.map(_.key))).toSet,
        Set[(String, Option[String])]((LinkKind.Blocks, Some(k2)), (LinkKind.Relates, Some(k3)))
      )
    } yield ()
  }

  test("Jira の書き出しのコメント「日時;作成者;本文」を分ける") {
    assertEquals(
      ImportService.comment("15/Nov/26 10:05 AM;5b10ac8d;本文; セミコロンも本文"),
      (Some(java.time.LocalDateTime.of(2026, 11, 15, 10, 5)), Some("5b10ac8d"), "本文; セミコロンも本文")
    )
    assertEquals(ImportService.comment("2026-11-15 14:30;花子;こんにちは")._1.map(_.getHour), Some(14))
    assertEquals(ImportService.comment("ただの; 本文"), (None, None, "ただの; 本文"))
  }

  withEnv("コメントを元の日時で取り込み、課題リンクを差し替え、課題キーをカスタムフィールドに残す") { env =>
    val pkey = "I" + UUID.randomUUID().toString.filter(_.isLetter).toUpperCase.take(6)
    for {
      a <- env.user("取り込み 花子")
      (adm, at) = a
      _ <- env.users.update(adm.id, Some(true), None)
      e <- env.user("編集 次郎")
      (ed, et) = e
      p <- env.post(at, "/api/projects", CreateProjectReq(pkey, "取り込み", None).asJson)
      pid = p._2.hcursor.get[UUID]("id").toOption.get
      _ <- env.put(at, s"/api/projects/$pid/members", SetMemberReq(ed.id, Roles.Edit).asJson)
      rows = List(
        ImportRow(
          "ログイン",
          ref = Some("K-1"),
          comments = List(
            "15/Nov/26 10:05 AM;編集 次郎;K-2 を先に",
            "16/Nov/26 9:00 AM;5b10ac8d;見ました"
          ).map(ImportComment.raw)
        ),
        ImportRow("画面", ref = Some("K-2"))
      )
      // 取り込みはプロジェクトの管理者だけ（編集者は、ほかの人を作成者にしたタスク・コメントを作れない）
      no <- env.post(et, s"/api/projects/$pid/import", ImportReq(rows, dryRun = true, Some("Jira の課題キー")).asJson)
      _ = assertEquals((no._1, no._2.hcursor.get[String]("code").toOption), (Status.Forbidden, Some("SKEA-3016")))
      // 確認では作らない
      _ <- env.post(at, s"/api/projects/$pid/import", ImportReq(rows, dryRun = true, Some("Jira の課題キー")).asJson)
      f0 <- env.get(at, s"/api/projects/$pid/fields").map(_._2.as[List[CustomFieldDto]].toOption.get)
      _ = assertEquals(f0, Nil)
      r <- env.post(at, s"/api/projects/$pid/import", ImportReq(rows, dryRun = false, Some("Jira の課題キー")).asJson)
      res = r._2.as[ImportResultDto].toOption.get
      _ = assertEquals((res.created, res.comments, res.rewritten), (2, 2, 1))
      fs <- env.get(at, s"/api/projects/$pid/fields").map(_._2.as[List[CustomFieldDto]].toOption.get)
      field = fs.find(_.name == "Jira の課題キー").get
      _ = assertEquals(field.kind, FieldKind.Text)
      k1 = res.keys("K-1")
      k2 = res.keys("K-2")
      d1 <- env.get(at, s"/api/tasks/$k1").map(_._2.as[TaskDetailDto].toOption.get)
      _ = assertEquals(d1.fields.get(field.id.toString), Some(Json.fromString("K-1")))
      cs <- env.get(at, s"/api/tasks/$k1/comments").map(_._2.as[List[CommentDto]].toOption.get)
      _ = assertEquals(cs.map(_.via), List("import", "import"))
      // メンバーにいる作成者はその人、いなければ取り込んだ人で、元の作成者を先頭に書く
      _ = assertEquals(cs.map(_.author.map(_.id)), List(Some(ed.id), Some(adm.id)))
      _ = assertEquals(cs.map(_.createdAt.toString.take(10)), List("2026-11-15", "2026-11-16"))
      _ = assertEquals(links(cs.head.body), List(k2 -> s"/tasks/$k2"))
      _ = assert(cs(1).html.contains("Jira でのコメント（5b10ac8d）"), cs(1).html)
    } yield ()
  }

  withEnv("画面で対応付けた人を、担当者・報告者・コメントの作成者にする") { env =>
    val pkey = "P" + UUID.randomUUID().toString.filter(_.isLetter).toUpperCase.take(6)
    for {
      a <- env.user("取り込み 四郎")
      (adm, at) = a
      _ <- env.users.update(adm.id, Some(true), None)
      e <- env.user("影長 五郎")
      (ed, _) = e
      p <- env.post(at, "/api/projects", CreateProjectReq(pkey, "人の対応", None).asJson)
      pid = p._2.hcursor.get[UUID]("id").toOption.get
      _ <- env.put(at, s"/api/projects/$pid/members", SetMemberReq(ed.id, Roles.Edit).asJson)
      rows = List(ImportRow(
        "作業",
        ref = Some("R-1"),
        assignee = Some("Goro Kagenaga"),
        reporter = Some("Automation for Jira"),
        comments = List(
          "15/Nov/26 10:05 AM;Goro Kagenaga;見ました",
          "16/Nov/26 9:00 AM;Automation for Jira;自動"
        ).map(ImportComment.raw)
      ))
      people = Map("Goro Kagenaga" -> ed.id.toString, "Automation for Jira" -> "")
      r <- env.post(at, s"/api/projects/$pid/import", ImportReq(rows, dryRun = false, None, None, people).asJson)
      res = r._2.as[ImportResultDto].toOption.get
      // 対応付けた人には「メンバーにいない」の警告を出さない
      _ = assertEquals(res.warnings.filter(_.contains("メンバーにいない")), Nil)
      t <- env.get(at, s"/api/tasks/${res.keys("R-1")}").map(_._2.as[TaskDetailDto].toOption.get)
      // 報告者を空にすると、取り込んだ人になる（タスクを作るときと同じ）
      _ = assertEquals((t.task.assignee.map(_.id), t.task.reporter.map(_.id)), (Some(ed.id), Some(adm.id)))
      cs <- env.get(at, s"/api/tasks/${res.keys("R-1")}/comments").map(_._2.as[List[CommentDto]].toOption.get)
      _ = assertEquals(cs.map(_.author.map(_.id)), List(Some(ed.id), Some(adm.id)))
      _ = assert(cs(1).html.contains("Jira でのコメント（Automation for Jira）"), cs(1).html)
    } yield ()
  }

  withEnv("ユーザ（問い合わせ）は、報告者・コメントの作成者にはなるが、担当者にはならない") { env =>
    val pkey = "U" + UUID.randomUUID().toString.filter(_.isLetter).toUpperCase.take(6)
    for {
      a <- env.user("取り込み 六郎")
      (adm, at) = a
      _ <- env.users.update(adm.id, Some(true), None)
      q <- env.user("問い合わせ 七子")
      (rq, _) = q
      p <- env.post(at, "/api/projects", CreateProjectReq(pkey, "問い合わせの取り込み", None).asJson)
      pid = p._2.hcursor.get[UUID]("id").toOption.get
      _ <- env.put(at, s"/api/projects/$pid/helpdesk", HelpdeskSettingsReq(true, true, Nil).asJson)
      _ <- env.put(at, s"/api/projects/$pid/members", SetMemberReq(rq.id, Roles.Requester).asJson).map(r =>
        assertEquals(r._1, Status.NoContent)
      )
      // 画面の候補（管理者だけが取れる）
      cands <- env.get(at, s"/api/projects/$pid/requesters").map(_._2.as[List[UserBrief]].toOption.get)
      _ = assertEquals(cands.map(_.id), List(rq.id))
      rows = List(ImportRow(
        "問い合わせ",
        ref = Some("H-1"),
        assignee = Some("Nanako"),
        reporter = Some("Nanako"),
        comments = List("15/Nov/26 10:05 AM;Nanako;よろしくお願いします").map(ImportComment.raw)
      ))
      r <- env.post(
        at,
        s"/api/projects/$pid/import",
        ImportReq(rows, dryRun = false, None, None, Map("Nanako" -> rq.id.toString)).asJson
      )
      res = r._2.as[ImportResultDto].toOption.get
      _ = assertEquals(res.warnings, List("1行目: 「Nanako」はユーザ（問い合わせ）のため、担当者を空にしました"))
      t <- env.get(at, s"/api/tasks/${res.keys("H-1")}").map(_._2.as[TaskDetailDto].toOption.get)
      _ = assertEquals((t.task.assignee.map(_.id), t.task.reporter.map(_.id)), (None, Some(rq.id)))
      cs <- env.get(at, s"/api/tasks/${res.keys("H-1")}/comments").map(_._2.as[List[CommentDto]].toOption.get)
      _ = assertEquals(cs.map(_.author.map(_.id)), List(Some(rq.id)))
    } yield ()
  }

  withEnv("ここにいない人は、名前を入れるとログインできない利用者として作り、取り込み直しても同じ人を使う") { env =>
    val pkey = "N" + UUID.randomUUID().toString.filter(_.isLetter).toUpperCase.take(6)
    val leaver = "退職 太郎 " + UUID.randomUUID().toString.take(6)
    for {
      a <- env.user("取り込み 八郎")
      (adm, at) = a
      _ <- env.users.update(adm.id, Some(true), None)
      p <- env.post(at, "/api/projects", CreateProjectReq(pkey, "いない人の取り込み", None).asJson)
      pid = p._2.hcursor.get[UUID]("id").toOption.get
      rows = List(ImportRow(
        "作業",
        ref = Some("N-1"),
        assignee = Some("Old Taro"),
        reporter = Some("Old Taro"),
        comments = List("15/Nov/26 10:05 AM;Old Taro;済みました").map(ImportComment.raw)
      ))
      req = ImportReq(rows, dryRun = false, None, None, Map("Old Taro" -> ""), newPeople = Map("Old Taro" -> leaver))
      // 確認では作らないが、警告も出さない
      d <- env.post(at, s"/api/projects/$pid/import", req.copy(dryRun = true).asJson)
      _ = assertEquals(d._2.as[ImportResultDto].toOption.get.warnings, Nil)
      r <- env.post(at, s"/api/projects/$pid/import", req.asJson)
      res = r._2.as[ImportResultDto].toOption.get
      _ = assertEquals(res.warnings, Nil)
      t <- env.get(at, s"/api/tasks/${res.keys("N-1")}").map(_._2.as[TaskDetailDto].toOption.get)
      shown = s"$leaver（無効）"
      _ = assertEquals((t.task.assignee.map(_.name), t.task.reporter.map(_.name)), (Some(shown), Some(shown)))
      cs <- env.get(at, s"/api/tasks/${res.keys("N-1")}/comments").map(_._2.as[List[CommentDto]].toOption.get)
      _ = assertEquals(cs.map(_.author.map(_.name)), List(Some(shown)))
      _ = assert(!cs.head.html.contains("Jira でのコメント"), cs.head.html)
      // 取り込み直しても、同じ名前の人を使う（増やさない）
      r2 <- env.post(at, s"/api/projects/$pid/import", req.copy(rows = rows.map(_.copy(ref = Some("N-2")))).asJson)
      t2 <- env.get(
        at,
        s"/api/tasks/${r2._2.as[ImportResultDto].toOption.get.keys("N-2")}"
      ).map(_._2.as[TaskDetailDto].toOption.get)
      _ = assertEquals(t2.task.reporter.map(_.id), t.task.reporter.map(_.id))
      // ログインできる利用者の候補（担当者の候補）には出ない
      aud <- env.get(at, s"/api/projects/$pid/audience").map(_._2.as[List[UserBrief]].toOption.get)
      _ = assert(!aud.exists(u => t.task.reporter.exists(_.id == u.id)))
    } yield ()
  }

  withEnv("ないスプリントは完了済みで作り、終わっていないタスクはバックログに入れる") { env =>
    val pkey = "S" + UUID.randomUUID().toString.filter(_.isLetter).toUpperCase.take(6)
    for {
      a <- env.user("取り込み 三郎")
      (adm, at) = a
      _ <- env.users.update(adm.id, Some(true), None)
      p <- env.post(at, "/api/projects", CreateProjectReq(pkey, "スプリントの取り込み", None).asJson)
      pid = p._2.hcursor.get[UUID]("id").toOption.get
      rows = List(
        ImportRow(
          "済んだ作業",
          ref = Some("Q-1"),
          status = Some("完了"),
          sprint = Some("202104-202106"),
          created = Some("05/4/21 10:00 午前"),
          resolved = Some("20/6/21 3:00 午後")
        ),
        ImportRow(
          "残った作業",
          ref = Some("Q-2"),
          status = Some("To Do"),
          sprint = Some("202104-202106"),
          created = Some("10/4/21 10:00 午前")
        )
      )
      // 確認では作らず、作ることを知らせる
      dry <- env.post(at, s"/api/projects/$pid/import", ImportReq(rows, dryRun = true, None).asJson)
      _ = assert(
        dry._2.as[ImportResultDto].toOption.get.warnings.exists(_.contains("「202104-202106」を、完了済みのスプリントとして作ります"))
      )
      s0 <- env.get(at, s"/api/projects/$pid/sprints?closed=true").map(_._2.as[List[SprintDto]].toOption.get)
      _ = assertEquals(s0, Nil)
      r <- env.post(at, s"/api/projects/$pid/import", ImportReq(rows, dryRun = false, None).asJson)
      res = r._2.as[ImportResultDto].toOption.get
      _ = assert(res.warnings.exists(_.contains("2行目: 終わっていないため")), res.warnings)
      ss <- env.get(at, s"/api/projects/$pid/sprints?closed=true").map(_._2.as[List[SprintDto]].toOption.get)
      _ = assertEquals(
        ss.map(x => (x.name, x.state, x.startDate, x.endDate)),
        List(("202104-202106", "closed", Some("2021-04-05"), Some("2021-06-20")))
      )
      t1 <- env.get(at, s"/api/tasks/${res.keys("Q-1")}").map(_._2.as[TaskDetailDto].toOption.get)
      t2 <- env.get(at, s"/api/tasks/${res.keys("Q-2")}").map(_._2.as[TaskDetailDto].toOption.get)
      _ = assertEquals((t1.task.sprintId, t2.task.sprintId), (Some(ss.head.id), None))
      // もう一度取り込んでも、同じ名前の完了済みのスプリントを使い、増やさない
      _ <- env.post(
        at,
        s"/api/projects/$pid/import",
        ImportReq(rows.take(1).map(_.copy(ref = Some("Q-3"))), dryRun = false, None).asJson
      )
      ss2 <- env.get(at, s"/api/projects/$pid/sprints?closed=true").map(_._2.as[List[SprintDto]].toOption.get)
      _ = assertEquals(ss2.size, 1)
    } yield ()
  }

  test("Jira の日時と添付ファイル「日時;作成者;名前;URL」を読む") {
    val zone = java.time.ZoneId.of("Asia/Tokyo")
    assertEquals(
      ImportService.dateTime("01/Mar/24 9:30 AM", zone).map(_.toString),
      Some("2024-03-01T00:30:00Z")
    )
    assertEquals(
      ImportService.dateTime("2024-03-04T12:00:00.000+0900", zone).map(_.toString),
      Some("2024-03-04T03:00:00Z")
    )
    assertEquals(ImportService.dateTime("2024-03-05", zone).map(_.toString), Some("2024-03-04T15:00:00Z"))
    assertEquals(ImportService.dateTime("きのう", zone), None)
    // 日本語の画面で書き出したもの（日/月/年の下2桁・午前午後）
    assertEquals(ImportService.dateTime("30/11/26 10:00 午後", zone).map(_.toString), Some("2026-11-30T13:00:00Z"))
    assertEquals(ImportService.dateTime("28/1/19 12:00 午前", zone).map(_.toString), Some("2019-01-27T15:00:00Z"))
    assertEquals(ImportService.dateTime("3/7/25", zone).map(_.toString), Some("2025-07-02T15:00:00Z"))
    assertEquals(
      ImportService.comment("25/9/26 9:44 午前;5b1a89d7;遅れました"),
      (Some(java.time.LocalDateTime.of(2026, 9, 25, 9, 44)), Some("5b1a89d7"), "遅れました")
    )
    assertEquals(
      ImportService.attachment("25/9/26 9:44 午前;ug:0f2b;画面.png;https://x.atlassian.net/secure/attachment/1/a.png")
        .flatMap(_._1),
      Some(java.time.LocalDateTime.of(2026, 9, 25, 9, 44))
    )
    assertEquals(
      ImportService.attachment(
        "02/Mar/24 10:00 AM;5b10ac8d;画面;1.png;https://x.atlassian.net/secure/attachment/1/a.png"
      ),
      Some((
        Some(java.time.LocalDateTime.of(2024, 3, 2, 10, 0)),
        Some("5b10ac8d"),
        "画面;1.png",
        "https://x.atlassian.net/secure/attachment/1/a.png"
      ))
    )
    assertEquals(
      ImportService.attachment("https://x.atlassian.net/secure/attachment/1/%E7%94%BB%E9%9D%A2.png").map(_._3),
      Some("画面.png")
    )
    assertEquals(ImportService.attachment("画面.png"), None)
  }

  withEnv("作成・更新・解決の日時を元の日時にし、添付ファイルを Jira から取って元の日時で付ける") { env =>
    val pkey = "I" + UUID.randomUUID().toString.filter(_.isLetter).toUpperCase.take(6)
    val site = "https://example.atlassian.net"
    val zone = java.time.ZoneId.of(apiCfg.timezone)
    def at(s: String) = ImportService.dateTime(s, zone).get
    for {
      a <- env.user("取り込み 花子")
      (adm, at0) = a
      _ <- env.users.update(adm.id, Some(true), None)
      e <- env.user("編集 次郎")
      (ed, _) = e
      p <- env.post(at0, "/api/projects", CreateProjectReq(pkey, "取り込み", None).asJson)
      pid = p._2.hcursor.get[UUID]("id").toOption.get
      _ <- env.put(at0, s"/api/projects/$pid/members", SetMemberReq(ed.id, Roles.Edit).asJson)
      rows = List(ImportRow(
        "ログイン",
        ref = Some("A-1"),
        status = Some("完了"),
        created = Some("01/Mar/24 9:30 AM"),
        updated = Some("2024-03-05 18:00"),
        resolved = Some("2024-03-04T12:00:00.000+0900"),
        description = Some("A-1 の説明\n!画面.png|thumbnail!\n*太字* と [^図.png]"),
        attachments = List(
          s"02/Mar/24 10:00 AM;編集 次郎;画面.png;$site/secure/attachment/10001/%E7%94%BB%E9%9D%A2.png",
          "02/Mar/24 10:00 AM;x;外.png;https://evil.example.com/secure/attachment/10002/x.png",
          s"02/Mar/24 10:00 AM;x;無い.png;$site/secure/attachment/10003/y.png",
          // 日本語の画面の書き出しの形（REST API の URL）
          s"02/Mar/24 10:00 AM;編集 次郎;図.png;$site/rest/api/3/attachment/content/10001"
        ).map(ImportAttachment.raw)
      ))
      // 認証がなければ添付は取り込まない（確認で知らせる）
      d0 <- env.post(at0, s"/api/projects/$pid/import", ImportReq(rows, dryRun = true).asJson)
      _ = assertEquals(
        d0._2.as[ImportResultDto].toOption.get.warnings,
        List("添付ファイル 4 件は、Jira の認証を入れていないため取り込みません")
      )
      bad <- env.post(
        at0,
        s"/api/projects/$pid/import",
        ImportReq(rows, dryRun = true, jira = Some(JiraAuth("ftp://x", None, "tok"))).asJson
      )
      _ = assertEquals((bad._1, bad._2.hcursor.get[String]("code").toOption), (Status.BadRequest, Some("SKEA-6109")))
      r <- env.post(
        at0,
        s"/api/projects/$pid/import",
        ImportReq(
          rows,
          dryRun = false,
          jira = Some(JiraAuth(site + "/", Some("me@example.com"), "tok")),
          jiraMarkup = true
        ).asJson
      )
      res = r._2.as[ImportResultDto].toOption.get
      _ = assertEquals((res.created, res.attachments), (1, 2))
      _ = assertEquals(
        res.warnings,
        List(
          "1行目: 添付ファイル「外.png」: Jira のサイトと違うホストのため取りません",
          "1行目: 添付ファイル「無い.png」: 取れませんでした（404）"
        )
      )
      k = res.keys("A-1")
      d <- env.get(at0, s"/api/tasks/$k").map(_._2.as[TaskDetailDto].toOption.get)
      _ = assertEquals(
        (d.task.createdAt, d.task.updatedAt, d.task.resolvedAt),
        (at("01/Mar/24 9:30 AM"), at("2024-03-05 18:00"), Some(at("2024-03-04T12:00:00.000+0900")))
      )
      _ = assertEquals(
        // 同じ日時の添付は並び順が決まらないので、名前で並べて比べる
        d.attachments.map(x => (x.fileName, x.size, x.contentType, x.createdBy.map(_.id), x.createdAt)).sortBy(_._1),
        List(
          ("画面.png", 3L, "image/png", Some(ed.id), at("02/Mar/24 10:00 AM")),
          ("図.png", 3L, "image/png", Some(ed.id), at("02/Mar/24 10:00 AM"))
        ).sortBy(_._1)
      )
      // Jira の記法で読み、本文の画像・添付へのリンクを取り込んだ添付につなぐ
      _ = {
        val img = d.attachments.find(_.fileName == "画面.png").get.url
        val fig = d.attachments.find(_.fileName == "図.png").get.url
        assert(d.descriptionHtml.contains(s"""<img src="$img" alt="画面.png""""), d.descriptionHtml)
        assert(
          d.descriptionHtml.contains("<strong>太字</strong>") && d.descriptionHtml.contains(s"""<a href="$fig""""),
          d.descriptionHtml
        )
      }
    } yield ()
  }

  test("同じ名前の添付は、コメントの日時までに付いた一番新しいもの（説明は一番新しいもの）. 内部の添付は内部コメントだけ") {
    val t0 = java.time.Instant.parse("2024-03-01T00:00:00Z")
    def f(id: Int, days: Int, internal: Boolean = false) =
      ImportService.EmbedFile(new UUID(0, id), "画面.png", t0.plusSeconds(days * 86400L), "image/png", internal)
    val files = List(f(1, 0), f(2, 10), f(3, 20, internal = true))
    def pick(when: Option[Int], internalOk: Boolean) =
      ImportService.pickAttachment(files, "画面.png", when.map(d => t0.plusSeconds(d * 86400L)), internalOk)
        .map(_.id.getLeastSignificantBits.toInt)
    assertEquals(pick(None, internalOk = false), Some(2))
    assertEquals(pick(Some(5), internalOk = false), Some(1))
    assertEquals(pick(Some(30), internalOk = false), Some(2))
    assertEquals(pick(Some(30), internalOk = true), Some(3))
    // 日時より前になければ、一番古いもの
    assertEquals(pick(Some(-1), internalOk = false), Some(1))
    // 内部の添付しかなければ、それを使う
    assertEquals(
      ImportService.pickAttachment(List(f(3, 0, internal = true)), "画面.png", None, false).map(_.id),
      Some(f(3, 0).id)
    )
    assertEquals(ImportService.pickAttachment(files, "ほか.png", None, true), None)
  }

  withEnv("本体を先に、添付をあとから取り込み直しても、説明・コメントの画像と添付へのリンクを埋め込む") { env =>
    val pkey = "E" + UUID.randomUUID().toString.filter(_.isLetter).toUpperCase.take(6)
    val site = "https://example.atlassian.net"
    val zone = java.time.ZoneId.of(apiCfg.timezone)
    def at(s: String) = ImportService.dateTime(s, zone).get
    val auth = Some(JiraAuth(site, Some("me@example.com"), "tok"))
    for {
      a <- env.user("埋め込み 花子")
      (adm, t0) = a
      _ <- env.users.update(adm.id, Some(true), None)
      p <- env.post(t0, "/api/projects", CreateProjectReq(pkey, "埋め込み", None).asJson)
      pid = p._2.hcursor.get[UUID]("id").toOption.get
      body = List(ImportRow(
        "画面の不具合",
        ref = Some("B-1"),
        description = Some("説明\n!画面.png|width=734,alt=\"x\"!\n資料は [^仕様.pdf]"),
        comments = List(
          ImportComment("前の画面 !画面.png!", at = Some("2024-03-01 10:00")),
          ImportComment("内部 !内部.png!", at = Some("2024-03-03 10:00"), internal = true)
        )
      ))
      r1 <- env.post(t0, s"/api/projects/$pid/import", ImportReq(body, dryRun = false, jiraMarkup = true).asJson)
      key = r1._2.as[ImportResultDto].toOption.get.keys("B-1")
      d1 <- env.get(t0, s"/api/tasks/$key").map(_._2.as[TaskDetailDto].toOption.get)
      _ = assert(
        d1.descriptionHtml.contains("<p>📎 画面.png</p>") && !d1.descriptionHtml.contains("<img"),
        d1.descriptionHtml
      )
      // 添付がまだないので、直しても埋め込めない
      e0 <- env.post(t0, s"/api/projects/$pid/import/embeds", Json.obj())
      _ = assertEquals(e0._2.as[ImportEmbedResultDto].toOption.get, ImportEmbedResultDto(0, 0))
      files = List(ImportRow(
        "画面の不具合",
        ref = Some("B-1"),
        attachments = List(
          ImportAttachment(s"$site/secure/attachment/10001/a.png", Some("画面.png"), Some("2024-03-02 10:00")),
          ImportAttachment(s"$site/secure/attachment/10001/b.png", Some("画面.png"), Some("2024-02-01 10:00")),
          ImportAttachment(s"$site/secure/attachment/10004/c.pdf", Some("仕様.pdf"), Some("2024-02-01 10:00")),
          ImportAttachment(
            s"$site/secure/attachment/10001/d.png",
            Some("内部.png"),
            Some("2024-03-03 09:00"),
            internal = true
          )
        )
      ))
      r2 <- env.post(
        t0,
        s"/api/projects/$pid/import",
        ImportReq(files, dryRun = false, jira = auth, jiraMarkup = true).asJson
      )
      res2 = r2._2.as[ImportResultDto].toOption.get
      // 説明の画像・リンク、前のコメントの画像、内部コメントの画像
      _ = assertEquals((res2.appended, res2.attachments, res2.embedded), (1, 4, 4))
      d <- env.get(t0, s"/api/tasks/$key").map(_._2.as[TaskDetailDto].toOption.get)
      url = (n: String, when: String) => d.attachments.find(x => x.fileName == n && x.createdAt == at(when)).get.url
      _ = {
        assert(d.descriptionHtml.contains(s"""<img src="${url("画面.png", "2024-03-02 10:00")}""""), d.descriptionHtml)
        assert(d.descriptionHtml.contains(s"""<a href="${url("仕様.pdf", "2024-02-01 10:00")}""""), d.descriptionHtml)
      }
      cs <- env.get(t0, s"/api/tasks/$key/comments").map(_._2.as[List[CommentDto]].toOption.get.sortBy(_.createdAt))
      _ = {
        // コメントの日時より前に付いた方の「画面.png」
        assert(cs(0).html.contains(s"""<img src="${url("画面.png", "2024-02-01 10:00")}""""), cs(0).html)
        assert(
          cs(1).internal && cs(1).html.contains(s"""<img src="${url("内部.png", "2024-03-03 09:00")}""""),
          cs(1).html
        )
      }
      // もう一度流しても、添付は足さず、埋め込み直しもしない
      r3 <- env.post(
        t0,
        s"/api/projects/$pid/import",
        ImportReq(files, dryRun = false, jira = auth, jiraMarkup = true).asJson
      )
      _ = assertEquals(
        r3._2.as[ImportResultDto].toOption.map(r => (r.attachments, r.skipped, r.embedded)),
        Some((0, 4, 0))
      )
      e1 <- env.post(t0, s"/api/projects/$pid/import/embeds", Json.obj())
      _ = assertEquals(e1._2.as[ImportEmbedResultDto].toOption.get, ImportEmbedResultDto(0, 0))
    } yield ()
  }

  withEnv("元の課題キーの番号をそのまま使う（keepNumbers）: 欠番を空け、ぶつかる行は作らず、削除したタスクの番号は使える") { env =>
    val pkey = "N" + UUID.randomUUID().toString.filter(_.isLetter).toUpperCase.take(6)
    val site = "https://example.atlassian.net/browse"
    def detail(t: String, key: String) = env.get(t, s"/api/tasks/$key").map(_._2.as[TaskDetailDto].toOption.get)
    def keyOf(r: (Status, Json)) = r._2.hcursor.get[String]("key").toOption.get
    for {
      a <- env.user("番号 花子")
      (adm, at) = a
      _ <- env.users.update(adm.id, Some(true), None)
      p <- env.post(at, "/api/projects", CreateProjectReq(pkey, "番号", None).asJson)
      pid = p._2.hcursor.get[UUID]("id").toOption.get
      // 先に 2 つ作り（-1・-2）、-1 を消す（論理削除でも番号は使える）
      t1 <- env.post(at, s"/api/projects/$pid/tasks", CreateTaskReq("消す").asJson).map(keyOf)
      t2 <- env.post(at, s"/api/projects/$pid/tasks", CreateTaskReq("残す").asJson).map(keyOf)
      _ = assertEquals((t1, t2), (s"$pkey-1", s"$pkey-2"))
      _ <- env.call(at, Method.DELETE, s"/api/tasks/$t1", None).map(r => assertEquals(r._1, Status.NoContent))
      rows = List(
        // 子を先に書いても、番号は元のキーで決まる
        ImportRow(
          "子",
          ref = Some("10003"),
          key = Some(s"$pkey-3"),
          parentRef = Some("10005"),
          description = Some(s"親は $site/$pkey-5")
        ),
        ImportRow(
          "親",
          ref = Some("10005"),
          key = Some(s"$pkey-5"),
          links = List(ImportLink(LinkKind.Relates, s"$pkey-3"))
        ),
        ImportRow("消したものと同じ番号", ref = Some("10001"), key = Some(s"$pkey-1")),
        ImportRow("ぶつかる", ref = Some("10002"), key = Some(s"$pkey-2")),
        ImportRow("ほかのキー", ref = Some("20009"), key = Some("X-9")),
        ImportRow("重なる", ref = Some("10006"), key = Some(s"$pkey-5"))
      )
      dry <- env.post(at, s"/api/projects/$pid/import", ImportReq(rows, dryRun = true, keepNumbers = true).asJson)
        .map(_._2.as[ImportResultDto].toOption.get)
      _ = assertEquals(
        (dry.created, dry.warnings),
        (
          3,
          List(
            s"3行目: 削除したタスクの $pkey-1 の番号を使います",
            s"4行目: $pkey-2 はすでにあるため取り込みません",
            s"5行目: 元の課題キー「X-9」から $pkey の番号を読めないため取り込みません",
            s"6行目: $pkey-5 は 2行目と重なるため取り込みません"
          )
        )
      )
      res <- env.post(at, s"/api/projects/$pid/import", ImportReq(rows, dryRun = false, keepNumbers = true).asJson)
        .map(_._2.as[ImportResultDto].toOption.get)
      _ = assertEquals(res.created, 3)
      _ = assertEquals(
        res.keys,
        Map("10003" -> s"$pkey-3", "10005" -> s"$pkey-5", "10001" -> s"$pkey-1")
      )
      c <- detail(at, s"$pkey-3")
      _ = assertEquals((c.task.title, c.task.parentId.isDefined), ("子", true))
      // 課題リンクの差し替えは、同じ番号のキーにつながる
      _ = assertEquals(links(c.description.get), List(s"$pkey-5" -> s"/tasks/$pkey-5"))
      _ = assertEquals(res.links, 1)
      _ <- detail(at, s"$pkey-1").map(d => assertEquals(d.task.title, "消したものと同じ番号"))
      _ <- detail(at, s"$pkey-2").map(d => assertEquals(d.task.title, "残す"))
      // 次の新しいタスクは、いちばん大きい番号の次（欠番の -4 は空けたまま）
      next <- env.post(at, s"/api/projects/$pid/tasks", CreateTaskReq("次").asJson).map(keyOf)
      _ = assertEquals(next, s"$pkey-6")
      _ <- env.get(at, s"/api/tasks/$pkey-4").map(r => assertEquals(r._1, Status.NotFound))
      // 番号を指定しない取り込みは、今までどおり続きの番号
      plain <- env.post(at, s"/api/projects/$pid/import", ImportReq(List(ImportRow("ふつう")), dryRun = false).asJson)
        .map(_._2.as[ImportResultDto].toOption.get)
      _ = assertEquals(plain.created, 1)
      _ <- detail(at, s"$pkey-7").map(d => assertEquals(d.task.title, "ふつう"))
    } yield ()
  }
}
