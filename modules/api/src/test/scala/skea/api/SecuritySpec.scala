package skea.api

import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import skea.core.*
import skea.shared.*

import java.util.UUID

/**
 * 仕上げの調査で直した権限まわり: 内部メモの添付（S1）、"ユーザ"へのユーザーの一覧（S2）、自動化の実行ユーザー（S3）、
 * admin スコープのキー（S7）、窓口からのまとめてのメンション・表示名（S8）。DB を使う（ApiDbSuite）。
 */
class SecuritySpec extends ApiDbSuite {

  private val png = Array[Byte](-119, 80, 78, 71, 13, 10, 26, 10, 1, 2, 3)

  private def enc(s: String) = java.net.URLEncoder.encode(s, "UTF-8")

  private def newKey(p: String) = p + UUID.randomUUID().toString.filter(_.isLetterOrDigit).toUpperCase.take(8)

  private def imgDoc(text: String, src: String): Json = Json.obj(
    "type" -> "doc".asJson,
    "content" -> Json.arr(
      Json.obj(
        "type" -> "paragraph".asJson,
        "content" -> Json.arr(Json.obj("type" -> "text".asJson, "text" -> text.asJson))
      ),
      Json.obj("type" -> "image".asJson, "attrs" -> Json.obj("src" -> src.asJson))
    )
  )

  /** ヘルプデスクのプロジェクトと、エージェント・"ユーザ"。 */
  private def helpdesk(env: Env) =
    for {
      a <- env.user("エージェント")
      r <- env.user("ユーザ")
      key = newKey("H")
      pid <- env.projects.create(key, "窓口", "", a._1.id).map(_.toOption.get)
      _ <- env.put(a._2, s"/api/projects/$pid/helpdesk", HelpdeskSettingsReq(true, false, Nil).asJson)
      _ <- env.put(a._2, s"/api/projects/$pid/members", SetMemberReq(r._1.id, Roles.Requester).asJson)
    } yield (a, r, pid)

  withEnv("S1: 内部メモに貼った添付は、窓口の一覧にもダウンロードにも出ない（公開のコメントに貼ると公開になる）") { env =>
    for {
      h <- helpdesk(env)
      ((_, at), (_, rt), pid) = h
      cr <- env.post(rt, s"/api/help/projects/$pid/tasks", HelpRequestReq("問い合わせ", None).asJson)
      k = cr._2.hcursor.get[String]("key").toOption.get
      // 内部メモの欄から上げる（internal=true）
      up <- env.upload(at, s"/api/tasks/$k/attachments?internal=true", "社外秘.png", MediaType.image.png, png)
      _ = assertEquals((up._1, up._2.hcursor.get[Boolean]("internal").toOption), (Status.Created, Some(true)))
      aid = up._2.hcursor.get[UUID]("id").toOption.get
      _ <-
        env.post(at, s"/api/tasks/$k/comments", CommentReq(imgDoc("内部", s"/api/attachments/$aid"), Some(true)).asJson)
      det <- env.get(rt, s"/api/help/tasks/$k").map(_._2.as[HelpTaskDetailDto].toOption.get)
      _ = assertEquals(det.attachments, Nil)
      _ <- env.get(rt, s"/api/help/attachments/$aid").map(r => assertEquals(r._1, Status.NotFound))
      _ <- env.get(at, s"/api/help/attachments/$aid").map(r => assertEquals(r._1, Status.Ok, "エージェントは開ける"))
      // 公開のコメントに貼ると、"ユーザ"にも見える
      _ <- env.post(at, s"/api/tasks/$k/comments", CommentReq(imgDoc("回答", s"/api/attachments/$aid")).asJson)
      det2 <- env.get(rt, s"/api/help/tasks/$k").map(_._2.as[HelpTaskDetailDto].toOption.get)
      _ = assertEquals(det2.attachments.map(_.id), List(aid))
      _ <- env.get(rt, s"/api/help/attachments/$aid").map(r => assertEquals(r._1, Status.Ok))
      // 公開の添付を内部メモで引用しても、"ユーザ"から見えなくならない
      _ <-
        env.post(at, s"/api/tasks/$k/comments", CommentReq(imgDoc("内部", s"/api/attachments/$aid"), Some(true)).asJson)
      _ <- env.get(rt, s"/api/help/attachments/$aid").map(r => assertEquals(r._1, Status.Ok, "公開のまま"))
    } yield ()
  }

  withEnv("S2: エージェントでない人には、ユーザーの一覧を返さない。メールアドレスでの一致は管理者だけ") { env =>
    for {
      h <- helpdesk(env)
      ((_, at), (_, rt), pid) = h
      tag = UUID.randomUUID().toString.take(8)
      mail = s"$tag@example.com"
      // 名前は毎回変える（テスト用の DB に同じ名前が溜まると、一覧の件数の上限からこぼれる）
      o <- env.user(s"名簿 三郎 $tag", Some(mail))
      e <- env.user("編集 四郎")
      (ed, et) = e
      _ <- env.put(at, s"/api/projects/$pid/members", SetMemberReq(ed.id, Roles.Edit).asJson)
      _ <- env.get(rt, "/api/users?q=" + enc("名簿")).map(r => assertEquals(r._2, Json.arr(), "\"ユーザ\"には返さない"))
      _ <- env.get(et, "/api/users?q=" + enc(s"名簿 三郎 $tag")).map(r =>
        assert(r._2.noSpaces.contains(o._1.id.toString), "エージェントは名前で引ける")
      )
      _ <- env.get(et, "/api/users?q=" + enc(mail)).map(r => assertEquals(r._2, Json.arr(), "編集者はメールアドレスでは引けない"))
      _ <- env.get(at, "/api/users?q=" + enc(mail)).map(r =>
        assert(r._2.noSpaces.contains(o._1.id.toString), "プロジェクトの管理者はメールアドレスで引ける")
      )
    } yield ()
  }

  withEnv("S3: ほかの人が実行ユーザーのルールの中身を変えると、実行ユーザーは保存した人になる") { env =>
    val trigger = Json.obj("type" -> "manual".asJson)
    def actions(text: String) = Json.arr(Json.obj("type" -> "comment".asJson, "text" -> text.asJson))
    for {
      a <- env.user("作成 一郎")
      (ua, at) = a
      b <- env.user("管理 二郎")
      (ub, bt) = b
      pid <- env.projects.create(newKey("R"), "自動化", "", ua.id).map(_.toOption.get)
      _ <- env.put(at, s"/api/projects/$pid/members", SetMemberReq(ub.id, Roles.Admin).asJson)
      r <-
        env.post(at, s"/api/projects/$pid/automations", RuleReq("ルール", true, trigger, actions("a"), Some(ua.id)).asJson)
      rule = r._2.as[RuleDto].toOption.get
      // 名前・有効だけなら、実行ユーザーはそのまま
      _ <- env.put(bt, s"/api/automations/${rule.id}", RuleReq("改名", true, trigger, actions("a"), Some(ua.id)).asJson)
      r1 <- env.integ.rule(rule.id).map(_.get)
      _ = assertEquals(r1.runner, Some(ua.id))
      // アクションを変えると、保存した人の権限で動く
      _ <- env.put(bt, s"/api/automations/${rule.id}", RuleReq("改名", true, trigger, actions("b"), Some(ua.id)).asJson)
      r2 <- env.integ.rule(rule.id).map(_.get)
      _ = assertEquals((r2.runAs, r2.runner), (Some(ub.id), Some(ub.id)))
      // 実行ユーザーを空にすると、最後に中身を保存した人
      _ <- env.put(at, s"/api/automations/${rule.id}", RuleReq("改名", true, trigger, actions("b"), None).asJson)
      r3 <- env.integ.rule(rule.id).map(_.get)
      _ = assertEquals(r3.runner, Some(ub.id))
    } yield ()
  }

  withEnv("S7: admin スコープのキーはプロジェクトで絞り込めない") { env =>
    for {
      a <- env.user("管理 太郎")
      (adm, at) = a
      _ <- env.users.update(adm.id, Some(true), None)
      pid <- env.projects.create(newKey("K"), "キー", "", adm.id).map(_.toOption.get)
      r <- env.post(at, "/api/me/api-keys", CreateApiKeyReq("k", List("read", "admin"), Some(List(pid)), None).asJson)
      _ = assertEquals((r._1, r._2.hcursor.get[String]("code").toOption), (Status.BadRequest, Some("SKEA-1029")))
    } yield ()
  }

  withEnv("S8: 窓口からのまとめてのメンションは無視し、\"ユーザ\"は表示名を変えられない") { env =>
    val all = Json.obj(
      "type" -> "doc".asJson,
      "content" -> Json.arr(Json.obj(
        "type" -> "paragraph".asJson,
        "content" -> Json.arr(Json.obj("type" -> "mention".asJson, "attrs" -> Json.obj("id" -> "r:all".asJson)))
      ))
    )
    for {
      h <- helpdesk(env)
      ((agent, _), (_, rt), pid) = h
      _ <- env.post(rt, s"/api/help/projects/$pid/tasks", HelpRequestReq("全員へ", Some(all)).asJson)
      ns <- env.activity.list(agent.id, Nil, unreadOnly = false, List(pid), None, 50)
      _ = assert(!ns.items.exists(_.kind == NotificationKind.Mention), ns.items)
      me <- env.get(rt, "/api/me")
      name = me._2.hcursor.get[String]("name").toOption.get
      _ <- env.call(rt, Method.PATCH, "/api/me", Some(UpdateMeReq(Some("管理者"), None).asJson)).map(r =>
        assertEquals(r._1, Status.Forbidden)
      )
      _ <- env.call(rt, Method.PATCH, "/api/me", Some(UpdateMeReq(Some(name), Some("UTC")).asJson)).map(r =>
        assertEquals(r._1, Status.NoContent, "名前を変えなければタイムゾーンは変えられる")
      )
    } yield ()
  }
}
