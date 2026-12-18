package skea.api

import cats.effect.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import doobie.postgres.circe.jsonb.implicits.*
import io.circe.Json
import io.circe.syntax.*
import skea.db.MailRow
import skea.shared.*

import java.time.Instant
import java.util.UUID

/** 通知のメール: 続けての変更を 1 通にまとめ、前後を出す. 件名に sruru に登録したアプリの名前を使う. DB を使う（ApiDbSuite）. */
class NotifyMailDbSpec extends ApiDbSuite {

  withEnv("通知のメール: 変更の前後・コメントの引用と編集・アプリの名前・HTML") { env =>
    def rows(uid: UUID): IO[List[MailRow]] =
      sql"""select id, user_id, to_address, project_id, subject, body, attempts, kind, detail from mail_outbox
            where user_id = $uid and sent_at is null and not skipped order by created_at""".query[
        MailRow
      ].to[List].transact(env.xa)
    for {
      a <- env.user("田中 一郎")
      (agent, at) = a
      w <- env.user("鈴木 二郎")
      (watcher, _) = w
      // 受け取る人が最後にログインしたときのアプリの名前（sruru に登録した名前）
      _ <- env.users.createSession(
        UUID.randomUUID().toString.getBytes,
        watcher.id,
        Instant.now().plusSeconds(3600),
        Some("""{"sbirds_app":"Ondeoma 課題管理"}""")
      )
      key = "N" + UUID.randomUUID().toString.filter(_.isLetterOrDigit).toUpperCase.take(8)
      pid <- env.projects.create(key, "通知", "", agent.id).map(_.toOption.get)
      _ <- env.put(at, s"/api/projects/$pid/members", SetMemberReq(watcher.id, Roles.Edit).asJson)
      c <- env.post(at, s"/api/projects/$pid/tasks", CreateTaskReq("ログイン", description = None).asJson)
      tid = c._2.hcursor.get[UUID]("id").toOption.get
      _ <- env.tasks.watch(tid, watcher.id)
      statuses <- env.projects.statuses(pid)
      done = statuses.find(_.category == StatusCategory.Done).get
      // 続けて 2 回変える（1 通にまとまる）
      _ <- env.call(
        at,
        org.http4s.Method.PATCH,
        s"/api/tasks/$tid",
        Some(Json.obj("title" -> "ログインできない".asJson, "description" -> "一行目\n二行目".asJson))
      )
      _ <- env.call(
        at,
        org.http4s.Method.PATCH,
        s"/api/tasks/$tid",
        Some(Json.obj("statusId" -> done.id.asJson, "assigneeId" -> watcher.id.asJson))
      )
      rs <- rows(watcher.id)
      // 担当の通知と、まとめた更新の通知
      _ = assertEquals(rs.size, 2, rs.map(_.subject))
      upd = rs.find(_.kind.contains(NotificationKind.Status)).get
      mail <- env.notifier.mailOf(watcher.id, "w@example.com", "鈴木", upd)
      _ = assert(mail.subject.startsWith(s"[Ondeoma 課題管理] $key-"), mail.subject)
      _ = assert(mail.subject.contains("「完了」になりました") && mail.subject.endsWith("- ログインできない"), mail.subject)
      _ = assert(mail.body.contains("タイトル: ログイン → ログインできない"), mail.body)
      _ = assert(
        mail.body.contains("ステータス: 作業前 → 完了") || mail.body.contains(s"ステータス: ${statuses.head.name} → ${done.name}"),
        mail.body
      )
      _ = assert(mail.body.contains("説明:\n  + 一行目\n  + 二行目"), mail.body)
      _ = assert(mail.html.exists(_.contains("line-through")), mail.html)
      _ = assertEquals(mail.thread, Some(tid.toString))
      // コメント: 送る前の編集は、引用を直すだけ
      cm <- env.post(at, s"/api/tasks/$tid/comments", CommentReq("よろしくおねがいしm".asJson).asJson)
      cid = cm._2.hcursor.get[UUID]("id").toOption.get
      _ <- env.put(at, s"/api/comments/$cid", Json.obj("body" -> "よろしくお願いします".asJson))
      cr <- rows(watcher.id).map(_.filter(_.kind.contains(NotificationKind.Comment)))
      _ = assertEquals(cr.size, 1)
      m2 <- env.notifier.mailOf(watcher.id, "w@example.com", "鈴木", cr.head)
      _ = assert(m2.body.contains("> よろしくお願いします") && !m2.body.contains("おねがいしm"), m2.body)
      // 送った後の編集は、前後を出す
      _ <- sql"update mail_outbox set sent_at = now() where user_id = ${watcher.id}".update.run.transact(env.xa)
      _ <- env.put(at, s"/api/comments/$cid", Json.obj("body" -> "よろしくお願いいたします".asJson))
      er <- rows(watcher.id)
      _ = assertEquals(er.size, 1)
      m3 <- env.notifier.mailOf(watcher.id, "w@example.com", "鈴木", er.head)
      _ = assert(m3.subject.contains("のコメントが編集されました"), m3.subject)
      _ = assert(m3.body.contains("コメント: よろしくお願いします → よろしくお願いいたします"), m3.body)
    } yield ()
  }
}
