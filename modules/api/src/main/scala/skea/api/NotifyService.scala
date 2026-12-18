package skea.api

import sbirds.db.*
import sbirds.observe.Log

import cats.effect.*
import cats.syntax.all.*
import skea.core.*
import skea.db.*
import sbirds.mail.{Mail, Mailer}
import skea.shared.*

import io.circe.Json
import io.circe.syntax.*

import java.util.UUID
import scala.concurrent.duration.*

/** 通知（画面内・メール・PWA のプッシュ通知・連携していればチャット（stui））。 */
final class NotifyService(activity: ActivityStore,
                          projects: ProjectStore,
                          users: UserStore,
                          help: HelpStore,
                          sessions: SessionAuth,
                          cfg: ApiConfig,
                          chat: Option[ChatNotifier] = None,
                          push: Option[sbirds.push.PushService] = None) {

  /** 利用者の名前（通知のメールの変更の前後に出す. 無効な人は出さない）. */
  def names(ids: Set[UUID]): IO[Map[UUID, String]] =
    users.namesAndEmails(ids.toList).map(_.map((id, n, _) => id -> n).toMap)

  /**
   * users（操作した本人を除く）に通知する。そのプロジェクトを閲覧できない人には送らない。
   * ヘルプデスクの"ユーザ"には、そのタスクが見えるときの決まった種類の通知だけを送り（内部コメント internal は送らない）、リンクは窓口の画面にする。
   * mail はメールに足す中身（タスク・変更の前後・引用）。メールは送るときに、アプリの名前（sruru に登録した名前）と HTML で作る（NotifyMail）。
   */
  def send(kind: String,
           to: Set[UUID],
           actor: Option[UUID],
           projectId: UUID,
           taskId: Option[UUID],
           commentId: Option[UUID],
           title: String,
           body: String,
           link: String,
           mailDelay: Int = 0,
           dedupe: Option[String] = None,
           internal: Boolean = false,
           mail: NotifyMail.Extra = NotifyMail.Extra()): IO[Unit] = {
    val targets = (to -- actor.toSet).toList
    IO.whenA(targets.nonEmpty)(sbirds.observe.Telemetry.span("notify.send", "kind" -> kind) {
      (
        actor.flatTraverse(a => users.find(a).map(_.map(_.name))),
        projects.find(projectId).map(_.map(_.name))
      ).tupled.flatMap { (actorName, projectName) =>
        def detail(link: String, requester: Boolean) = {
          val d = NotifyMail.Detail(
            kind,
            title,
            actorName.toList,
            projectName,
            mail.taskKey,
            mail.taskTitle,
            mail.changes,
            mail.quote,
            Option(body).filter(_.nonEmpty),
            link,
            taskId.map(_.toString)
          )
          if requester then NotifyMail.forRequester(d) else d
        }
        def mailBody(link: String) = List(
          actorName.fold("")(n => s"$n さんの操作です。\n\n"),
          title,
          "",
          body.take(2000),
          "",
          s"${cfg.publicUrl}$link",
          "",
          "-- ",
          "skea（通知の設定は画面右上のメニュー →「個人設定」で変えられます）"
        ).mkString("\n")
        def deliver(uid: UUID, link: String, requester: Boolean = false): IO[Unit] =
          IO.whenA(mail.inApp)(activity.notify(
            uid,
            kind,
            Some(projectId),
            taskId,
            commentId,
            actor,
            title,
            body
          ).void) *>
            activity.enqueueMail(
              Some(uid),
              None,
              Some(projectId),
              s"[skea] $title",
              mailBody(link),
              dedupe.map(d => s"$d:$uid"),
              mailDelay,
              Some(kind),
              Some(detail(link, requester).asJson),
              NotifyService.mergeDetail
            ) *>
            sbirds.observe.Metrics.count("skea.notifications.sent", "kind" -> kind) *>
            // この端末で受け取る設定（PWA のプッシュ通知）にしていれば、ブラウザを閉じていても知らせる（裏で送る）
            push.traverse_(_.send(
              uid,
              sbirds.push.PushMessage(
                title,
                actorName.fold(body)(n => s"$n さん: $body").take(500),
                link,
                Some(s"${taskId.getOrElse(projectId)}:$kind")
              )
            ).start.void) *>
            // チャットへは裏で送る（遅れや失敗で操作を止めない）
            chat.traverse_(_.send(uid, kind, title, actorName.fold(body)(n => s"$n さん: $body"), link).start.void)
        // そのプロジェクトを閲覧できる有効なユーザーだけに送る（エージェントはまとめて引く。"ユーザ"は、そのタスクが見えるときだけ）
        projects.audience(projectId, cfg.adminGroups).map(_.map(_.id).toSet).flatMap { agents =>
          targets.traverse_ { uid =>
            if agents(uid) then deliver(uid, link)
            else if internal || !NotifyService.requesterKinds(kind) then IO.unit
            else
              sessions.sessionFor(uid).flatMap(_.flatTraverse(s => projects.role(projectId, s))).flatMap {
                case Some(r) if !r.isAgent =>
                  taskId.fold(IO.pure(false))(help.canSee(_, uid)).ifM(
                    deliver(uid, NotifyService.helpLink(link), requester = true),
                    IO.unit
                  )
                case _ => IO.unit
              }
          }
        }
      }
    }).handleErrorWith(e => Log.report(ErrorCode.NotifyFailed, "", e))
  }

  /**
   * 送るメール. 中身（detail）があれば、宛先の人が最後にログインしたときのアプリの名前（sruru に登録した名前）で、
   * 件名・文字の本文・HTML を作る。前の版が入れた行は、件名・本文をそのまま送る。
   */
  private[api] def mailOf(uid: UUID, addr: String, name: String, row: MailRow): IO[Mail] =
    row.detail.flatMap(_.as[NotifyMail.Detail].toOption) match {
      case None => IO.pure(Mail(addr, name, row.subject, row.body))
      case Some(d) =>
        users.latestSessionClaims(uid).handleError(_ => None).map { claims =>
          val app = sbirds.auth.AppNames.selfName(claims, NotifyService.DefaultApp)
          val c = NotifyMail.content(d, app, cfg.publicUrl)
          Mail(addr, name, NotifyMail.subject(d, app), c.text, Some(c.html(app)), d.thread)
        }
    }

  /** メールの送信ワーカー（30秒ごと）。送信時点でまだ閲覧できるかを確かめる。 */
  def mailLoop(mailer: Option[Mailer]): IO[Nothing] =
    Periodic.run(20.seconds, 30.seconds, ErrorCode.MailWorkerFailed) {
      mailer match {
        case None => activity.processMail(50)(_ => IO.pure(OutboxResult.Skip("SMTP が設定されていません")))
        case Some(m) =>
          activity.processMail(50) { row =>
            (row.userId, row.toAddress) match {
              case (Some(uid), _) =>
                // 送るときに、その種類のメールを止めていないかを確かめる（notify_pref）
                activity.mailTarget(uid, row.kind).flatMap {
                  case None => IO.pure(OutboxResult.Skip("宛先のユーザーが無効か、メールアドレスがありません"))
                  case Some((addr, name)) =>
                    val stillVisible = row.projectId.fold(IO.pure(true))(pid =>
                      sessions.sessionFor(uid).flatMap(_.fold(IO.pure(false))(s =>
                        projects.role(pid, s).map(_.isDefined)
                      ))
                    )
                    stillVisible.ifM(
                      mailOf(uid, addr, name, row).flatMap(mail =>
                        sbirds.observe.Telemetry.span("mail.send")(m.send(mail))
                      ).as(OutboxResult.Sent)
                        .flatTap(_ => sbirds.observe.Metrics.count("skea.mails.sent")),
                      IO.pure(OutboxResult.Skip("宛先がプロジェクトを閲覧できなくなりました"))
                    )
                }
              case (None, Some(addr)) => m.send(Mail(addr, addr, row.subject, row.body)).as(OutboxResult.Sent)
              case _ => IO.pure(OutboxResult.Skip("宛先がありません"))
            }
          }
      }
    }
}

object NotifyService {

  /** 送信待ちの中身（JSON）を足し合わせる. 読めなければ新しい方. */
  def mergeDetail(old: Json, next: Json): Json =
    (old.as[NotifyMail.Detail], next.as[NotifyMail.Detail]) match {
      case (Right(o), Right(n)) => NotifyMail.merge(o, n).asJson
      case _ => next
    }

  /** アプリの名前が読めないときの名前. */
  val DefaultApp = "skea"

  /** ヘルプデスクの"ユーザ"に送る通知の種類（担当・期限・自動化・項目の更新などのエージェント向けのものは送らない）。 */
  val requesterKinds: Set[String] =
    Set(NotificationKind.Comment, NotificationKind.Status, NotificationKind.Mention, NotificationKind.Shared)

  /** エージェントの画面のリンク（/tasks/KEY…）を、"ユーザ"の窓口の画面（/help/t/KEY…）にする。 */
  def helpLink(link: String): String =
    if link.startsWith("/tasks/") then "/help/t/" + link.stripPrefix("/tasks/") else link
}
