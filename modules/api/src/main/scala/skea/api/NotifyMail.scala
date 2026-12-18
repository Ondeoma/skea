package skea.api

import io.circe.Codec
import sbirds.mail.{MailBlock, MailChange, MailContent}
import skea.shared.NotificationKind

/**
 * 通知のメールの中身. 送信待ち（mail_outbox.detail）に JSON で持ち、送るときに件名・文字の本文・HTML を作る.
 * 同じタスクの続けての変更は、merge で 1 通にまとめる（項目ごとに、最初の「前」と最後の「後」を残す）.
 */
object NotifyMail {

  /** 項目の変更（field は TaskPatch のキー・"comment" など. label は表示名. before・after は表示する文字）. */
  final case class Change(field: String, label: String, before: String, after: String) derives Codec.AsObject

  /** 通知を送る側が足す中身. inApp が false なら、画面内の通知は出さない（メールだけ）. */
  final case class Extra(taskKey: Option[String] = None,
                         taskTitle: Option[String] = None,
                         changes: List[Change] = Nil,
                         quote: Option[String] = None,
                         inApp: Boolean = true)

  /** メールの中身. heading は何があったか（画面内の通知の題と同じ）, summary は変更・引用が無いときの本文. */
  final case class Detail(kind: String,
                          heading: String,
                          actors: List[String],
                          project: Option[String],
                          taskKey: Option[String],
                          taskTitle: Option[String],
                          changes: List[Change],
                          quote: Option[String],
                          summary: Option[String],
                          link: String,
                          thread: Option[String]) derives Codec.AsObject

  /** 窓口の"ユーザ"に見せてよい変更（担当者・カスタムフィールドなどのエージェント向けのものは出さない）. */
  val RequesterFields: Set[String] = Set("statusId", "title", "description", "comment")

  /** 本文・引用に出す長さの上限. */
  val MaxText = 4000

  def clip(s: String): String = if s.length <= MaxText then s else s.take(MaxText) + "…"

  /** 窓口の"ユーザ"向けに、見せない変更を外す. */
  def forRequester(d: Detail): Detail = d.copy(changes = d.changes.filter(c => RequesterFields(c.field)))

  /**
   * まだ送っていないメール（old）に、新しい通知（next）を足す.
   * 書いたばかりのコメントの編集は、引用を新しい本文にするだけにする（受け取る人は前の本文を見ていない）.
   */
  def merge(old: Detail, next: Detail): Detail = {
    val actors = (old.actors ++ next.actors).distinct
    if old.changes.isEmpty && old.quote.isDefined && next.changes.forall(_.field == "comment") then
      old.copy(
        actors = actors,
        quote = next.changes.lastOption.map(_.after).orElse(next.quote).orElse(old.quote),
        taskTitle = next.taskTitle.orElse(old.taskTitle)
      )
    else {
      val fields = (old.changes ++ next.changes).map(_.field).distinct
      val changes = fields.flatMap { f =>
        val (o, n) = (old.changes.find(_.field == f), next.changes.find(_.field == f))
        val c = (o, n) match {
          case (Some(a), Some(b)) => b.copy(before = a.before)
          case _ => o.orElse(n).get
        }
        Option.when(c.before != c.after)(c)
      }
      val kinds = Set(old.kind, next.kind)
      val kind = if kinds.size == 1 then next.kind
      else if kinds(NotificationKind.Status) then NotificationKind.Status else next.kind
      val heading =
        if old.heading == next.heading then next.heading
        else next.taskKey.orElse(old.taskKey).fold(next.heading)(k => updatedHeading(k, changes))
      next.copy(
        kind = kind,
        heading = heading,
        actors = actors,
        changes = changes,
        quote = next.quote.orElse(old.quote),
        taskTitle = next.taskTitle.orElse(old.taskTitle)
      )
    }
  }

  /** まとめた変更の見出し（ステータスが変わっていれば、変わった先を出す）. */
  def updatedHeading(key: String, changes: List[Change]): String = {
    val others = changes.filterNot(_.field == "statusId").map(_.label).distinct
    changes.find(_.field == "statusId") match {
      case Some(s) => s"$key が「${s.after}」になりました" + (if others.isEmpty then "" else others.mkString("（ほかに ", "・", "）"))
      case None => s"$key が更新されました" + (if others.isEmpty then "" else others.mkString("（", "・", "）"))
    }
  }

  /** 件名. アプリの名前（sruru に登録した名前）を頭に付け、タスクの題名を後ろに付ける. */
  def subject(d: Detail, app: String): String = {
    val title =
      d.taskTitle.map(_.trim).filter(_.nonEmpty).fold("")(t => s" - ${if t.length > 60 then t.take(60) + "…" else t}")
    s"[$app] ${d.heading}$title"
  }

  /** 中身（文字の本文と HTML の元）. publicUrl はリンクの頭. */
  def content(d: Detail, app: String, publicUrl: String): MailContent = {
    val url = s"${publicUrl.stripSuffix("/")}${d.link}"
    val help = d.link.startsWith("/help/")
    val task = d.taskKey.map(k => MailBlock.Heading(d.taskTitle.fold(k)(t => s"$k $t"), Some(url)))
    val meta =
      (d.project.map(p => s"プロジェクト: $p") ++
        Option.when(d.actors.nonEmpty)(s"操作した人: ${d.actors.map(_ + " さん").mkString("、")}")).mkString("　")
    val changes =
      Option.when(d.changes.nonEmpty)(MailBlock.Changes(d.changes.map(c => MailChange(c.label, c.before, c.after))))
    val quote = d.quote.filter(_.trim.nonEmpty).map(q =>
      MailBlock.Quote(clip(q), Option.when(d.actors.nonEmpty)(s"${d.actors.last} さん"))
    )
    val summary = d.summary.filter(s => s.trim.nonEmpty && !d.taskTitle.contains(s) && changes.isEmpty && quote.isEmpty)
    MailContent(
      task.toList ++
        List(MailBlock.Text(d.heading)) ++
        Option.when(meta.nonEmpty)(MailBlock.Note(meta)) ++
        changes ++ quote ++ summary.map(s => MailBlock.Text(clip(s))) ++
        List(
          MailBlock.Button(if help then "問い合わせを開く" else if d.taskKey.isDefined then "タスクを開く" else "開く", url),
          MailBlock.Note(s"このメールは $app の通知です。通知の設定は、画面右上のメニュー →「個人設定」で変えられます。")
        )
    )
  }
}
