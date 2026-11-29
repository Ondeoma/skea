package skea.api

import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import skea.shared.*

import java.util.UUID

/**
 * 取り込み（CSV・Jira）: 説明の中の課題リンクを、取り込んだタスクへのリンクに差し替え、課題どうしのリンクを張る。
 * 後から取り込んだ課題へのリンクも、前に取り込んだタスクの説明で差し替える。DB を使う（ApiDbSuite）。
 */
class ImportSpec extends ApiDbSuite {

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
      _ = assertEquals(links(d1.description.get), List(k2 -> s"/tasks/$k2"))
      // 取り込まれていない課題はそのまま
      _ =
        assert(d1.descriptionHtml.contains("J-3") && d1.descriptionHtml.contains(s"[仕様|$site/J-9]"), d1.descriptionHtml)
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
      _ = assertEquals(links(d1b.description.get), List(k2 -> s"/tasks/$k2", k3 -> s"/tasks/$k3"))
      _ = assert(d1b.descriptionHtml.contains(s"[仕様|$site/J-9]"))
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
          )
        ),
        ImportRow("画面", ref = Some("K-2"))
      )
      // フィールドがなく、管理者でなければ作れない
      no <- env.post(et, s"/api/projects/$pid/import", ImportReq(rows, dryRun = true, Some("Jira の課題キー")).asJson)
      _ = assertEquals((no._1, no._2.hcursor.get[String]("code").toOption), (Status.Forbidden, Some("SKEA-6108")))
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
}
