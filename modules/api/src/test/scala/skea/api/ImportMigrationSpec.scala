package skea.api

import io.circe.Json
import io.circe.syntax.*
import cats.effect.IO
import cats.syntax.all.*
import org.http4s.*
import org.http4s.headers.{Authorization, `Content-Type`}
import skea.shared.*

import java.util.UUID

/**
 * ヘルプデスクへの移行の取り込み: 内部のコメント・添付、カスタムフィールド、共有先、取り込んだタスクへの追加（同じものは足さない）、
 * 確認での解決できなかった行、管理者だけが日時・作成者を指定できるコメント。DB を使う（ApiDbSuite）。
 */
class ImportMigrationSpec extends ApiDbSuite {

  /** Jira の代わり: API トークンが合えば、REST API で添付ファイルを返す. */
  override protected def jiraApp: HttpApp[IO] = HttpApp[IO] { req =>
    val ok = req.headers.get[Authorization].exists(_.credentials ==
      Authorization(BasicCredentials("me@example.com", "tok")).credentials)
    if ok && req.uri.path.renderString.startsWith("/rest/api/3/attachment/content/") then
      IO.pure(Response[IO](Status.Ok).withEntity("png").withContentType(`Content-Type`(MediaType.image.png)))
    else IO.pure(Response[IO](Status.NotFound))
  }

  private val site = "https://example.atlassian.net"
  private val auth = Some(JiraAuth(site, Some("me@example.com"), "tok"))

  withEnv("移行: 内部のコメント・添付、カスタムフィールド、共有先を取り込み、取り込み直しでは足りないものだけを足す") { env =>
    val pkey = "M" + UUID.randomUUID().toString.filter(_.isLetter).toUpperCase.take(6)
    def result(r: (Status, Json)) = r._2.as[ImportResultDto].toOption.getOrElse(fail(r._2.noSpaces))
    def comments(t: String, key: String) =
      env.get(t, s"/api/tasks/$key/comments").map(_._2.as[List[CommentDto]].toOption.get)
    val me = "移行 花子 " + UUID.randomUUID().toString.take(6)
    for {
      a <- env.user(me)
      (adm, at) = a
      _ <- env.users.update(adm.id, Some(true), None)
      r1 <- env.user("問い合わせ 一郎", Some(s"ichiro-${UUID.randomUUID().toString.take(6)}@example.jp"))
      (rq, _) = r1
      p <- env.post(at, "/api/projects", CreateProjectReq(pkey, "移行", None).asJson)
      pid = p._2.hcursor.get[UUID]("id").toOption.get
      _ <- env.put(at, s"/api/projects/$pid/helpdesk", HelpdeskSettingsReq(true, false, Nil).asJson)
      _ <- env.put(at, s"/api/projects/$pid/members", SetMemberReq(rq.id, Roles.Requester).asJson)
      top <- env.post(at, s"/api/projects/$pid/requester-groups", RequesterGroupReq("全社", None).asJson)
        .map(_._2.hcursor.get[UUID]("id").toOption.get)
      b2b <- env.post(at, s"/api/projects/$pid/requester-groups", RequesterGroupReq("B2B", Some(top)).asJson)
        .map(_._2.hcursor.get[UUID]("id").toOption.get)
      _ <-
        env.post(at, s"/api/projects/$pid/fields", CustomFieldReq("顧客名", FieldKind.Text, Nil, required = false).asJson)
      _ <- env.post(
        at,
        s"/api/projects/$pid/fields",
        CustomFieldReq("発生時刻", FieldKind.DateTime, Nil, required = false).asJson
      )
      _ <- env.post(
        at,
        s"/api/projects/$pid/fields",
        CustomFieldReq("ドメイン", FieldKind.Select, List("a.example", "b.example"), required = false).asJson
      )
      defs <- env.projects.fields(pid)
      fid = defs.map(f => f.name -> f.id.toString).toMap
      row = ImportRow(
        "注文が反映されない",
        ref = Some("KHT-1"),
        reporter = Some(rq.name),
        comments = List(
          ImportComment.raw("15/Nov/26 10:05 AM;問い合わせ 一郎;よろしくお願いします"),
          ImportComment("社内で確認します", at = Some("2026-11-15T11:00:00+09:00"), author = Some(me), internal = true)
        ),
        fields = Map(
          "顧客名" -> Json.fromString("株式会社サンプル"),
          "発生時刻" -> Json.fromString("15/Nov/26 9:30 AM"),
          "ドメイン" -> Json.fromString("a.example"),
          "ない項目" -> Json.fromString("x")
        ),
        shareGroups = List("全社 › B2B", "ないグループ"),
        shareUsers = List(rq.name, "知らない人")
      )
      // 確認: 解決できなかった行と、内部コメントの数
      d <- env.post(at, s"/api/projects/$pid/import", ImportReq(List(row), dryRun = true).asJson).map(result)
      _ = assertEquals((d.created, d.comments, d.internalComments), (1, 2, 1))
      _ = assertEquals(d.unresolved, Map("fields" -> List(1), "shareGroups" -> List(1), "shareUsers" -> List(1)))
      // 取り込み
      r <- env.post(at, s"/api/projects/$pid/import", ImportReq(List(row), dryRun = false).asJson).map(result)
      _ = assertEquals((r.created, r.comments, r.internalComments), (1, 2, 1))
      k = r.keys("KHT-1")
      det <- env.get(at, s"/api/tasks/$k").map(_._2.as[TaskDetailDto].toOption.get)
      // 報告者が"ユーザ"なので、問い合わせの印が付く
      _ = assert(det.task.inquiry, "問い合わせの印")
      _ = assertEquals(det.fields.get(fid("顧客名")), Some(Json.fromString("株式会社サンプル")))
      _ = assertEquals(det.fields.get(fid("ドメイン")), Some(Json.fromString("a.example")))
      _ = assert(det.fields.get(fid("発生時刻")).flatMap(_.asString).exists(_.startsWith("2026-11-15T09:30")), det.fields)
      sh <- env.help.shares(det.task.id, pid)
      _ = assertEquals((sh.groups.map(_.id), sh.users.map(_.id)), (List(b2b), List(rq.id)))
      cs <- comments(at, k)
      _ = assertEquals(cs.map(c => (c.internal, c.author.map(_.id))), List((false, Some(rq.id)), (true, Some(adm.id))))
      // 取り込み直し: タスクは作らず、新しいコメント（OA の内部メモ）と内部の添付だけを足す
      again = row.copy(
        comments = row.comments :+ ImportComment("OA-7 で修正しました", at = Some("2026-11-20 10:00"), internal = true),
        attachments = List(ImportAttachment(
          s"$site/rest/api/3/attachment/content/20001",
          name = Some("ログ.txt"),
          at = Some("2026-11-20 10:00"),
          internal = true
        ))
      )
      r2 <- env.post(at, s"/api/projects/$pid/import", ImportReq(List(again), dryRun = false, jira = auth).asJson)
        .map(result)
      _ = assertEquals((r2.created, r2.appended, r2.comments, r2.attachments, r2.skipped), (0, 1, 1, 1, 2))
      cs2 <- comments(at, k)
      _ = assertEquals(cs2.size, 3)
      _ = assert(cs2.last.internal)
      det2 <- env.get(at, s"/api/tasks/$k").map(_._2.as[TaskDetailDto].toOption.get)
      _ = assertEquals(det2.attachments.map(x => (x.fileName, x.internal)), List(("ログ.txt", true)))
      // コメントだけの行（タイトルなし. ref は取り込んだ課題のキー）も足せる. 同じものは足さない
      memo = ImportRow("", ref = Some("KHT-1"), comments = List(ImportComment("OA のメモ", internal = true)))
      r3 <- env.post(at, s"/api/projects/$pid/import", ImportReq(List(memo, again), dryRun = false, jira = auth).asJson)
        .map(result)
      _ = assertEquals((r3.created, r3.appended, r3.comments, r3.attachments, r3.skipped), (0, 2, 1, 0, 4))
      _ <- comments(at, k).map(c => assertEquals(c.size, 4))
      // エージェントが報告者なら印は付かない. inquiry を書けばそのとおりにし、取り込み直しでも付け直せる
      own <- env.post(
        at,
        s"/api/projects/$pid/import",
        ImportReq(
          List(
            ImportRow("社内作業", ref = Some("KHT-2"), reporter = Some(me)),
            ImportRow("電話", ref = Some("KHT-3"), inquiry = Some(true))
          ),
          dryRun = false
        ).asJson
      ).map(result)
      inq = (key: String) =>
        env.get(at, s"/api/tasks/${own.keys(key)}").map(_._2.as[TaskDetailDto].toOption.get.task.inquiry)
      _ <- (inq("KHT-2"), inq("KHT-3")).tupled.map(x => assertEquals(x, (false, true)))
      _ <- env.post(
        at,
        s"/api/projects/$pid/import",
        ImportReq(List(ImportRow("", ref = Some("KHT-2"), inquiry = Some(true))), dryRun = false).asJson
      )
      _ <- inq("KHT-2").map(x => assert(x, "取り込み直しで印を付け直す"))
    } yield ()
  }

  withEnv("コメントの日時・作成者の指定と、通知しない投稿は、プロジェクトの管理者だけ（監査ログに残す）") { env =>
    val pkey = "C" + UUID.randomUUID().toString.filter(_.isLetter).toUpperCase.take(6)
    for {
      a <- env.user("管理 花子")
      (adm, at) = a
      e <- env.user("編集 次郎")
      (ed, et) = e
      w <- env.user("書き手 三郎")
      (wr, _) = w
      pid <- env.projects.create(pkey, "コメント", "", adm.id).map(_.toOption.get)
      _ <- env.put(at, s"/api/projects/$pid/members", SetMemberReq(ed.id, Roles.Edit).asJson)
      _ <- env.put(at, s"/api/projects/$pid/members", SetMemberReq(wr.id, Roles.Edit).asJson)
      k <- env.post(at, s"/api/projects/$pid/tasks", CreateTaskReq("タスク").asJson)
        .map(_._2.hcursor.get[String]("key").toOption.get)
      req = CommentReq(
        Json.fromString("昔のコメント"),
        createdAt = Some("2024-03-01T10:00:00+09:00"),
        author = Some(wr.name),
        notifyUsers = Some(false)
      )
      // JSON では notify と書く
      _ = assertEquals(req.asJson.hcursor.get[Boolean]("notify").toOption, Some(false))
      denied <- env.post(et, s"/api/tasks/$k/comments", req.asJson)
      _ =
        assertEquals((denied._1, denied._2.hcursor.get[String]("code").toOption), (Status.Forbidden, Some("SKEA-6111")))
      ok <- env.post(at, s"/api/tasks/$k/comments", req.asJson)
      _ = assertEquals(ok._1, Status.Created, ok._2.noSpaces)
      c = ok._2.as[CommentDto].toOption.get
      _ = assertEquals(c.author.map(_.id), Some(wr.id))
      _ = assertEquals(c.createdAt, java.time.Instant.parse("2024-03-01T01:00:00Z"))
      unknown <- env.post(at, s"/api/tasks/$k/comments", req.copy(author = Some("いない人")).asJson)
      _ = assertEquals(unknown._2.hcursor.get[String]("code").toOption, Some("SKEA-6112"))
      badDate <- env.post(at, s"/api/tasks/$k/comments", req.copy(createdAt = Some("きのう")).asJson)
      _ = assertEquals(badDate._2.hcursor.get[String]("code").toOption, Some("SKEA-6113"))
      log <- env.activity.auditLog(None, Some("comment.as"), 10)
      _ = assert(log.exists(_.detail.hcursor.get[String]("commentId").toOption.contains(c.id.toString)), log)
      // ふつうの投稿は、編集の人もこれまでどおり
      plain <- env.post(et, s"/api/tasks/$k/comments", CommentReq(Json.fromString("ふつう")).asJson)
      _ = assertEquals(plain._1, Status.Created)
    } yield ()
  }
}
