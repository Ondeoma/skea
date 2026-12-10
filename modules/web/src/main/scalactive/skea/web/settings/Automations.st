<script lang="scala">
import skea.web.*
import skea.web.parts.*
import io.circe.Json
import io.circe.parser.parse
import io.circe.syntax.*
import skea.shared.*

import java.util.UUID
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js
import scala.util.{Failure, Success}

// 自動化のルール: トリガー（イベント・定期・手動・受信 Webhook）＋ 条件 ＋ アクション（条件分岐・Web リクエストを含む）
case class State(rules: RV[List[RuleDto]] = RV(Nil),
                 runs: RV[List[RunDto]] = RV(Nil),
                 editing: RV[Option[Option[RuleDto]]] = RV(None),
                 name: RV[String] = RV(""),
                 enabled: RV[Boolean] = RV(true),
                 ttype: RV[String] = RV("task_created"),
                 from: RV[String] = RV(""),
                 to: RV[String] = RV(""),
                 fields: RV[String] = RV(""),
                 // 定期トリガーのスケジュール
                 freq: RV[String] = RV("daily"),
                 time: RV[String] = RV("09:00"),
                 zone: RV[String] = RV("Asia/Tokyo"),
                 days: RV[Set[Int]] = RV(Set.empty),
                 monthly: RV[String] = RV("day"),
                 dom: RV[String] = RV("1"),
                 nth: RV[String] = RV("1"),
                 wday: RV[String] = RV("1"),
                 every: RV[String] = RV("1"),
                 unit: RV[String] = RV("day"),
                 endMode: RV[String] = RV("none"),
                 endDate: RV[String] = RV(""),
                 maxRuns: RV[String] = RV(""),
                 start: RV[String] = RV(""),
                 preview: RV[Option[SchedulePreviewDto]] = RV(None),
                 showRuns: RV[Boolean] = RV(false),
                 query: RV[String] = RV(""),
                 condition: RV[String] = RV(""),
                 actions: RV[String] = RV("[]"),
                 runAs: RV[String] = RV(""),
                 error: RV[String] = RV(""),
                 help: RV[Boolean] = RV(false),
                 // カード式の編集: アクションの並び・条件の行・選んでいるカード（trigger・cond・a<番号>）
                 steps: RV[List[Json]] = RV(Nil),
                 condMode: RV[String] = RV("all"),
                 condRows: RV[List[(String, String, String)]] = RV(Nil),
                 condComplex: RV[Boolean] = RV(false),
                 sel: RV[String] = RV("trigger"),
                 adding: RV[Option[String]] = RV(None),
                 jsonMode: RV[Boolean] = RV(false))

def initState() = State()


def load(s: State): Unit = {
  Api.get[List[RuleDto]](s"/api/projects/${Store.pid}/automations").foreach(s.rules := _)
  Api.get[List[RunDto]](s"/api/projects/${Store.pid}/automation-runs?limit=50").foreach(s.runs := _)
}

def mounted(s: State): Unit = {
  load(s)
  // スケジュールを変えたら、次の実行を出し直す
  watch(scheduleText(s), false)((_, _) => refreshPreview(s))
  watch(s.ttype, false)((_, _) => refreshPreview(s))
}

val triggerTypes: List[(String, String)] = List(
  "task_created" -> "タスクが作成されたとき",
  "task_updated" -> "タスクが更新されたとき",
  "status_changed" -> "ステータスが変わったとき",
  "comment_added" -> "コメントが追加されたとき",
  "worklog_added" -> "作業時間が記録されたとき",
  "commit_linked" -> "コミットがリンクされたとき",
  "pull_linked" -> "プルリクエストがリンクされたとき",
  "pull_merged" -> "リンクしたプルリクエストがマージされたとき",
  "sprint_started" -> "スプリントが開始されたとき",
  "sprint_completed" -> "スプリントが完了したとき",
  "scheduled" -> "スケジュール（毎日・毎週・毎月・カスタム）",
  "manual" -> "手動（タスク画面のボタン）",
  "incoming_webhook" -> "外部から Webhook を受け取ったとき"
)
def triggerLabel(t: String): String = triggerTypes.find(_._1 == t).map(_._2).getOrElse(t)

private def csv(s: String): Json = s.split(',').map(_.trim).filter(_.nonEmpty).toList.asJson
private def pretty(j: Json): String = j.spaces2

def edit(s: State, r: Option[RuleDto]): Unit = {
  val t = r.map(_.trigger).getOrElse(Json.obj("type" -> "task_created".asJson)).hcursor
  def str(k: String) = t.get[List[String]](k).map(_.mkString(", ")).orElse(t.get[String](k)).getOrElse("")
  s.name := r.map(_.name).getOrElse("")
  s.enabled := r.forall(_.enabled)
  s.ttype := t.get[String]("type").getOrElse("task_created")
  s.from := str("from"); s.to := str("to"); s.fields := str("fields")
  loadSchedule(s, t)
  s.query := t.get[String]("query").getOrElse("")
  s.condition := t.downField("condition").focus.filterNot(_.isNull).map(pretty).getOrElse("")
  s.actions := r.map(x => pretty(x.actions)).getOrElse("[\n  {\"type\": \"comment\", \"text\": \"自動化: {{task.key}}\"}\n]")
  s.runAs := r.flatMap(_.runAs).map(_.id.toString).getOrElse("")
  s.error := ""
  s.jsonMode := false; s.sel := "trigger"; s.adding := None
  fromText(s)
  s.editing := Some(r)
  refreshPreview(s)
}

def trigger(s: State): Either[String, Json] = {
  val base = s.ttype.v match {
    case "status_changed"   => Json.obj("from" -> csv(s.from.v), "to" -> csv(s.to.v))
    case "task_updated"     => Json.obj("fields" -> csv(s.fields.v))
    case "scheduled"        => Json.obj("schedule" -> schedule(s), "query" -> Option(s.query.v).filter(_.nonEmpty).asJson)
    case "incoming_webhook" => Json.obj("query" -> Option(s.query.v).filter(_.nonEmpty).asJson)
    case _                  => Json.obj()
  }
  val cond = if (s.condition.v.trim.isEmpty) Right(Json.Null) else parse(s.condition.v).left.map(e => s"条件の JSON が正しくありません: ${e.message}")
  cond.map(c => Json.obj("type" -> s.ttype.v.asJson).deepMerge(base).deepMerge(Json.obj("condition" -> c)).dropNullValues)
}

def save(s: State): Unit = {
  s.error := ""
  if (!s.jsonMode.v) toText(s)
  (trigger(s), parse(s.actions.v).left.map(e => s"アクションの JSON が正しくありません: ${e.message}")) match {
    case (Left(e), _) => s.error := e
    case (_, Left(e)) => s.error := e
    case (Right(t), Right(a)) =>
      val r = RuleReq(s.name.v, s.enabled.v, t, a, Option(s.runAs.v).filter(_.nonEmpty).map(UUID.fromString))
      val f = s.editing.v.flatten match {
        case Some(x) => Api.putUnit(s"/api/automations/${x.id}", r.asJson)
        case None    => Api.post[RuleDto](s"/api/projects/${Store.pid}/automations", r.asJson).map(_ => ())
      }
      f.onComplete {
        case Success(_) => s.editing := None; load(s)
        case Failure(e) => s.error := e.getMessage
      }
  }
}

/** スケジュールのルールを今すぐ 1 回動かす（結果は下の実行結果に出る） */
def runNow(s: State, r: RuleDto): Unit =
  Toasts.report(Api.post[Json](s"/api/automations/${r.id}/run", Json.obj())) { j =>
    Toasts.show(s"実行を始めました（${j.hcursor.get[Int]("queued").getOrElse(0)} 件）。結果は「実行結果」に出ます")
    scala.scalajs.js.timers.setTimeout(3000)(load(s))
  }

def isScheduled(r: RuleDto): Boolean = r.trigger.hcursor.get[String]("type").contains("scheduled")

def remove(s: State, r: RuleDto): Unit =
  Dialog.confirm(s"ルール「${r.name}」を削除しますか？") { Toasts.report(Api.delete(s"/api/automations/${r.id}"))(_ => load(s)) }

def toggle(s: State, r: RuleDto): Unit =
  Toasts.report(Api.putUnit(s"/api/automations/${r.id}", RuleReq(r.name, !r.enabled, r.trigger, r.actions, r.runAs.map(_.id)).asJson))(_ => load(s))

/** テンプレート（トリガーの種類・条件・アクション）. */
val templates: List[(String, String, String, String, String)] = List(
  ("完了したらコメントする", "status_changed", "", """[{"type": "comment", "text": "{{actor.name}} さんが完了にしました（{{today}}）"}]""", ""),
  ("担当者がいなければ報告者を担当にする", "task_created", """{"field": "task.assignee", "op": "empty"}""", """[{"type": "assign", "user": "reporter"}]""", ""),
  ("バグにはサブタスク「再現手順の確認」を作る", "task_created", """{"field": "task.labels", "op": "contains", "value": "バグ"}""",
    """[{"type": "create_subtask", "title": "再現手順の確認: {{task.title}}", "assignee": "{{task.assignee.id}}"}]""", ""),
  ("毎朝、期限切れのタスクを担当者に通知する", "scheduled", "",
    """[{"type": "notify", "users": "assignee", "message": "期日（{{task.dueDate}}）を過ぎています"}]""", "is:overdue"),
  ("外部 API を呼んで結果で分岐する", "manual", "", """[
  {"type": "web_request", "method": "POST", "url": "https://example.com/api/check",
   "headers": {"Content-Type": "application/json"}, "body": {"key": "{{task.key}}", "title": "{{task.title}}"}, "saveAs": "res"},
  {"type": "if", "condition": {"field": "res.status", "op": "eq", "value": 200},
   "then": [{"type": "comment", "text": "チェック結果: {{res.body.result}}"}, {"type": "transition", "status": "完了"}],
   "else": [{"type": "comment", "text": "チェックに失敗しました（HTTP {{res.status}}）"}]}
]""", ""),
  ("受け取った Webhook からタスクを作る", "incoming_webhook", "",
    """[{"type": "create_task", "title": "{{webhookData.title | default:外部からの依頼}}", "description": "{{webhookData.body}}"}]""", ""),
  ("サブタスクがすべて完了したら親を完了にする", "status_changed", "",
    """[{"type": "for_each", "target": "parent", "actions": [
  {"type": "if", "condition": {"field": "task.subtasks.status", "op": "not_in", "value": "作業前,進行中,待機中"},
   "then": [{"type": "transition", "status": "完了"}]}]}]""", "")
)

def applyTemplateName(s: State, name: String): Unit = {
  templates.find(_._1 == name).foreach { (n, tt, c, a, q) =>
    if (s.name.v.isEmpty) s.name := n
    s.ttype := tt; s.condition := c; s.actions := a; s.query := q
    if (!s.jsonMode.v) fromText(s)
    if (tt == "status_changed" && n.startsWith("完了")) s.to := "完了"
    if (tt == "scheduled") { s.freq := "daily"; s.time := "09:00" }
  }
}

// ---------------------------------------------------------------- スケジュール

val freqs = List("daily" -> "毎日", "weekly" -> "毎週", "weekdays" -> "平日（月〜金）", "monthly" -> "毎月", "custom" -> "カスタム")
val units = List("minute" -> "分", "hour" -> "時間", "day" -> "日", "week" -> "週", "month" -> "月")
val dayNames = List(1 -> "月", 2 -> "火", 3 -> "水", 4 -> "木", 5 -> "金", 6 -> "土", 7 -> "日")
val monthlyOpts = List("day" -> "日付で（毎月 N 日）", "weekday" -> "曜日で（第 N 何曜日）")
val nthOpts = List("1" -> "第1", "2" -> "第2", "3" -> "第3", "4" -> "第4", "-1" -> "最終")
val endOpts = List("none" -> "終了日なし", "date" -> "特定の日付まで", "count" -> "特定の回数の実行後")
/** タイムゾーンの一覧（ブラウザが持っていればすべて） */
val zones: List[String] =
  try js.Dynamic.global.Intl.supportedValuesOf("timeZone").asInstanceOf[js.Array[String]].toList
  catch { case _: Throwable => List("Asia/Tokyo", "UTC") }

/** トリガーの schedule（以前の形の time・intervalMinutes も読む） */
def loadSchedule(s: State, t: io.circe.ACursor): Unit = {
  val c = t.downField("schedule")
  def str(k: String, d: String) = c.get[String](k).toOption.orElse(c.get[Int](k).toOption.map(_.toString)).getOrElse(d)
  if (c.succeeded) {
    s.freq := str("freq", "daily"); s.time := str("time", "09:00"); s.zone := str("zone", "Asia/Tokyo")
    s.days := c.get[List[Int]]("days").toOption.getOrElse(Nil).toSet
    s.monthly := str("monthly", "day"); s.dom := str("dayOfMonth", "1"); s.nth := str("nth", "1"); s.wday := str("weekday", "1")
    s.every := str("every", "1"); s.unit := str("unit", "day"); s.start := str("start", "")
    s.endDate := str("endDate", ""); s.maxRuns := str("maxRuns", "")
    s.endMode := (if (s.endDate.v.nonEmpty) "date" else if (s.maxRuns.v.nonEmpty) "count" else "none")
  } else {
    // 以前の形: 毎日の時刻か、N 分ごと
    val iv = t.get[Int]("intervalMinutes").toOption
    s.freq := (if (iv.isDefined) "custom" else "daily"); s.unit := (if (iv.isDefined) "minute" else "day")
    s.every := iv.fold("1")(_.toString); s.time := t.get[String]("time").getOrElse("09:00"); s.zone := "Asia/Tokyo"
    s.days := Set.empty; s.monthly := "day"; s.dom := "1"; s.nth := "1"; s.wday := "1"; s.start := ""
    s.endMode := "none"; s.endDate := ""; s.maxRuns := ""
  }
  s.showRuns := false
}

def schedule(s: State): Json = {
  val f = s.freq.v
  val custom = f == "custom"
  val u = s.unit.v
  Json.obj(
    "freq" -> f.asJson,
    "time" -> Option.when(!(custom && (u == "minute" || u == "hour")))(s.time.v).filter(_.nonEmpty).asJson,
    "zone" -> Option(s.zone.v).filter(_.nonEmpty).asJson,
    "days" -> Option.when(f == "weekly" || (custom && u == "week"))(s.days.v.toList.sorted).asJson,
    "monthly" -> Option.when(f == "monthly" || (custom && u == "month"))(s.monthly.v).asJson,
    "dayOfMonth" -> Option.when(showMonthly(s).v && s.monthly.v == "day")(s.dom.v.toIntOption).flatten.asJson,
    "nth" -> Option.when(showMonthly(s).v && s.monthly.v == "weekday")(s.nth.v.toIntOption).flatten.asJson,
    "weekday" -> Option.when(showMonthly(s).v && s.monthly.v == "weekday")(s.wday.v.toIntOption).flatten.asJson,
    "every" -> Option.when(custom)(s.every.v.toIntOption).flatten.asJson,
    "unit" -> Option.when(custom)(u).asJson,
    "start" -> Option(s.start.v).filter(_.nonEmpty).map(x => if (x.length == 16) x + ":00" else x).asJson,
    "endDate" -> Option.when(s.endMode.v == "date")(s.endDate.v).filter(_.nonEmpty).asJson,
    "maxRuns" -> Option.when(s.endMode.v == "count")(s.maxRuns.v.toIntOption).flatten.asJson
  ).dropNullValues
}

def scheduleText(s: State) = computed { if (s.ttype.v == "scheduled") schedule(s).noSpaces else "" }

def refreshPreview(s: State): Unit =
  if (s.ttype.v != "scheduled" || s.editing.v.isEmpty) s.preview := None
  else {
    val req = SchedulePreviewReq(schedule(s), s.editing.v.flatten.map(_.id))
    Api.post[SchedulePreviewDto](s"/api/projects/${Store.pid}/automations/schedule-preview", req.asJson).foreach(s.preview := Some(_))
  }

def showDays(s: State) = computed { s.freq.v == "weekly" || (s.freq.v == "custom" && s.unit.v == "week") }
def showMonthly(s: State) = computed { s.freq.v == "monthly" || (s.freq.v == "custom" && s.unit.v == "month") }
def showTime(s: State) = computed { !(s.freq.v == "custom" && (s.unit.v == "minute" || s.unit.v == "hour")) }
def toggleDay(s: State, d: Int): Unit = s.days := (if (s.days.v(d)) s.days.v - d else s.days.v + d)
def dayCls(s: State, d: Int): String = if (s.days.v(d)) "day on" else "day"

/** 実行の日時（スケジュールのタイムゾーンで. 曜日つき） */
def runText(t: Timestamp, zone: String): String =
  t.toDate.asInstanceOf[js.Dynamic].toLocaleString("ja-JP", js.Dynamic.literal(
    "timeZone" -> zone, "year" -> "numeric", "month" -> "2-digit", "day" -> "2-digit", "weekday" -> "short",
    "hour" -> "2-digit", "minute" -> "2-digit")).asInstanceOf[String]
def nextText(s: State) = computed {
  s.preview.v match {
    case None => ""
    case Some(p) if p.error.isDefined => p.error.get
    case Some(p) => p.runs.headOption.fold("（この先は実行されません）")(t => s"${runText(t, p.zone)}（${p.zone}）")
  }
}
def previewRuns(s: State) = computed { s.preview.v.toList.flatMap(p => p.runs.map(t => runText(t, p.zone))) }

/** 一覧の「次回の実行」 */
def ruleNext(r: RuleDto): String = r.nextRunAt.map(Fmt.dateTime).getOrElse("")

// ---------------------------------------------------------------- カード式の編集

/** アクションの入力欄. kind: text・textarea・json・status・assignee・user・label・sprint・tasktype・priority・markup・method・notifyto・foreach・fieldname */
case class Field(key: String, label: String, kind: String, hint: String = "")

/** アクションの種類（JSON の type・名前・アイコン・入力欄） */
val actionSpecs: List[(String, String, String, List[Field])] = List(
  ("transition", "ステータスを変える", "🔀", List(Field("status", "ステータス", "status"))),
  ("assign", "担当者を変える", "👤", List(Field("user", "担当者", "assignee", "空にすると担当者を外します"))),
  ("set_field", "項目を変える", "✏️", List(Field("field", "項目", "fieldname"), Field("value", "値", "text", "差し込みの値も使えます（例: {{today+7}}）"))),
  ("add_label", "ラベルを足す", "🏷️", List(Field("label", "ラベル", "label"))),
  ("remove_label", "ラベルを外す", "🏷️", List(Field("label", "ラベル", "label"))),
  ("add_watcher", "ウォッチャーを足す", "👀", List(Field("user", "ユーザー", "user"))),
  ("comment", "コメントする", "💬", List(Field("text", "コメント（Markdown）", "textarea"))),
  ("create_subtask", "サブタスクを作る", "➕", List(Field("title", "タイトル", "text"), Field("assignee", "担当者", "user"), Field("description", "説明（Markdown）", "textarea"))),
  ("create_task", "タスクを作る", "🆕", List(Field("projectKey", "プロジェクトのキー", "text", "空ならこのプロジェクト"), Field("taskType", "種類", "tasktype"),
    Field("title", "タイトル", "text"), Field("description", "説明", "textarea"), Field("markup", "説明の書き方", "markup"), Field("assignee", "担当者", "user"),
    Field("status", "ステータス", "status"), Field("priority", "優先度", "priority"), Field("sprint", "スプリント", "sprint"))),
  ("set_sprint", "スプリントを変える", "🏃", List(Field("sprint", "スプリント", "sprint"))),
  ("send_email", "メールを送る", "✉️", List(Field("to", "宛先（カンマ区切り）", "text"), Field("subject", "件名", "text"), Field("body", "本文", "textarea"))),
  ("notify", "通知する", "🔔", List(Field("users", "送る相手", "notifyto"), Field("message", "メッセージ", "textarea"))),
  ("web_request", "Web リクエストを送る", "🌐", List(Field("method", "メソッド", "method"), Field("url", "URL", "text"), Field("headers", "ヘッダー（JSON）", "json"),
    Field("body", "本文（JSON か文字）", "json"), Field("saveAs", "結果を入れる変数", "text", "例: res → {{res.status}}・{{res.body.xxx}}"))),
  ("set_var", "変数を決める", "📦", List(Field("name", "変数の名前", "text"), Field("value", "値", "text"))),
  ("if", "条件で分ける（If / Else）", "⑂", Nil),
  ("for_each", "関連するタスクごとに繰り返す", "🔁", List(Field("target", "対象", "foreach"))),
  ("log", "ログに残す", "📝", List(Field("message", "メッセージ", "text")))
)
def specOf(t: String) = actionSpecs.find(_._1 == t)
val actionTypeOpts = actionSpecs.map(x => Opt(x._1, x._2, icon = x._3))

/** 文字の欄に差し込める値 */
val smartOpts: List[Opt] = List(
  "{{task.key}}" -> "タスクのキー", "{{task.title}}" -> "タイトル", "{{task.status.name}}" -> "ステータス", "{{task.assignee.name}}" -> "担当者",
  "{{task.reporter.name}}" -> "報告者", "{{task.dueDate}}" -> "期日", "{{task.url}}" -> "タスクの URL", "{{actor.name}}" -> "操作した人",
  "{{project.key}}" -> "プロジェクトのキー", "{{today}}" -> "今日", "{{today+1}}" -> "明日", "{{today+7}}" -> "1週間後", "{{today+1m}}" -> "1か月後",
  "{{today+1 | date:yyyy-MM}}" -> "明日の年月（2027-01）", "{{today | date:yyyy年M月d日}}" -> "今日（2026年12月3日）"
).map((v, l) => Opt(v, s"$l  $v"))

/** 選択肢（プロジェクトのステータス・メンバー・ラベル・スプリントなど） */
def optsFor(kind: String) = computed {
  val m = Store.meta.v
  def names(xs: List[String]) = xs.map(x => Opt(x, x))
  val people = m.toList.flatMap(_.members.map(_.user.name)).distinct
  kind match {
    case "status" => names(m.toList.flatMap(_.statuses.map(_.name)))
    case "assignee" => Opt("reporter", "報告者") :: Opt("actor", "操作した人") :: names(people)
    case "user" => names(people) :+ Opt("reporter", "報告者") :+ Opt("actor", "操作した人")
    case "label" => names(m.toList.flatMap(_.labels.map(_.name)))
    case "sprint" => Opt("active", "進行中のスプリント") :: Opt("backlog", "バックログ") :: names(m.toList.flatMap(_.sprints.filter(_.state != "closed").map(_.name)))
    case "tasktype" => TaskType.all.map(t => Opt(t, TaskType.label(t)))
    case "priority" => Priority.all.map(p => Opt(p, Priority.label(p)))
    case "markup" => List(Opt("jira", "Jira の記法（* 箇条書き・h1. 見出し など）"))
    case "method" => names(List("GET", "POST", "PUT", "PATCH", "DELETE"))
    case "notifyto" => List(Opt("assignee", "担当者"), Opt("reporter", "報告者"), Opt("watchers", "ウォッチャー"), Opt("assignee,reporter,watchers", "担当者・報告者・ウォッチャー"))
    case "foreach" => List(Opt("subtasks", "サブタスク"), Opt("parent", "親タスク"), Opt("linked", "リンクしたタスク"))
    case "fieldname" => List("title" -> "タイトル", "description" -> "説明", "dueDate" -> "期日", "startDate" -> "開始日", "priority" -> "優先度",
      "type" -> "種類", "assignee" -> "担当者").map((k, v) => Opt(k, v)) ++ names(m.toList.flatMap(_.fields.map(_.name)))
    case _ => Nil
  }
}
def clearLabelFor(kind: String): String = kind match {
  case "markup" => "Markdown"
  case "assignee" => "（担当者を外す）"
  case "sprint" | "status" | "tasktype" | "priority" | "user" => "（指定しない）"
  case _ => "（選ぶ）"
}

/** 選んでいるアクションの位置（sel = "a:0"・"a:0/then/1" のような、配列の番号と枝の名前の並び） */
def selPath(s: State): Option[List[String]] = Option(s.sel.v).filter(_.startsWith("a:")).map(_.drop(2).split("/").toList)
private def branchOf(j: Json, br: String): List[Json] = j.hcursor.downField(br).focus.flatMap(_.asArray).map(_.toList).getOrElse(Nil)
private def stepAt(list: List[Json], path: List[String]): Option[Json] = path match {
  case List(i) => i.toIntOption.flatMap(list.lift)
  case i :: br :: rest => i.toIntOption.flatMap(list.lift).flatMap(j => stepAt(branchOf(j, br), rest))
  case _ => None
}
/** 入れ物（cont: Nil は一番上、"0" :: "then" :: … は枝の中）の配列を f で変える */
private def mapList(list: List[Json], cont: List[String], f: List[Json] => List[Json]): List[Json] = cont match {
  case i :: br :: rest =>
    list.zipWithIndex.map((j, n) => if (i.toIntOption.contains(n)) j.mapObject(_.add(br, Json.fromValues(mapList(branchOf(j, br), rest, f)))) else j)
  case _ => f(list)
}
private def contOf(path: String): List[String] = if (path.isEmpty) Nil else path.split("/").toList
def selStep(s: State): Option[Json] = selPath(s).flatMap(stepAt(s.steps.v, _))
def isIfSel(s: State) = computed { selStep(s).exists(_.hcursor.get[String]("type").contains("if")) }
def fieldsOf(s: State) = computed { selStep(s).flatMap(j => specOf(j.hcursor.get[String]("type").getOrElse(""))).map(_._4).getOrElse(Nil) }
def selTitle(s: State) = computed { selStep(s).map(stepTitle).getOrElse("") }

def stepStr(s: State, k: String): String =
  selStep(s).flatMap(_.hcursor.downField(k).focus).filterNot(_.isNull).map(j => j.asString.getOrElse(j.noSpaces)).getOrElse("")
def stepJsonText(s: State, k: String): String =
  selStep(s).flatMap(_.hcursor.downField(k).focus).filterNot(_.isNull).map(j => j.asString.getOrElse(j.spaces2)).getOrElse("")
/** 選択肢の欄に出す値（種類・優先度は「タスク」「高」のような書き方も選択肢の値に合わせる） */
def stepShows(s: State, f: Field) = computed {
  val v = stepStr(s, f.key)
  f.kind match {
    case "tasktype" => TaskType.parse(v).getOrElse(v)
    case "priority" => Priority.parse(v).getOrElse(v)
    case _ => v
  }
}

private def updateSel(s: State)(f: io.circe.JsonObject => io.circe.JsonObject): Unit =
  selPath(s).foreach(p => s.steps := mapList(s.steps.v, p.init, _.zipWithIndex.map((j, n) => if (p.last.toIntOption.contains(n)) j.mapObject(f) else j)))
def setStep(s: State, k: String, v: String): Unit = updateSel(s)(o => if (v.isEmpty) o.remove(k) else o.add(k, v.asJson))
def appendStep(s: State, k: String, v: String): Unit = if (v.nonEmpty) setStep(s, k, stepStr(s, k) + v)
/** JSON の欄（読めなければ、本文だけは文字として残す） */
def setStepJson(s: State, k: String, v: String): Unit =
  if (v.trim.isEmpty) updateSel(s)(_.remove(k))
  else parse(v) match {
    case Right(j) => s.error := ""; updateSel(s)(_.add(k, j))
    case Left(e) if k == "body" => updateSel(s)(_.add(k, v.asJson))
    case Left(e) => s.error := s"「$k」の JSON が正しくありません: ${e.message}"
  }

def stepTitle(j: Json): String = specOf(j.hcursor.get[String]("type").getOrElse("")).map(_._2).getOrElse(j.hcursor.get[String]("type").getOrElse("?"))
def stepIcon(j: Json): String = specOf(j.hcursor.get[String]("type").getOrElse("")).map(_._3).getOrElse("⚙️")
/** カードに出す要約 */
def stepSummary(j: Json): String = {
  val c = j.hcursor
  def g(k: String) = c.get[String](k).toOption.filter(_.nonEmpty)
  val t = c.get[String]("type").getOrElse("")
  val parts = t match {
    case "transition" => g("status").map(x => s"「$x」へ").toList
    case "assign" => List(g("user").fold("担当者を外す")(u => if (u == "reporter") "報告者" else if (u == "actor") "操作した人" else u))
    case "set_field" => List(g("field").getOrElse("") + " = " + g("value").getOrElse(""))
    case "add_label" | "remove_label" => g("label").toList
    case "add_watcher" => g("user").toList
    case "comment" => g("text").toList
    case "create_subtask" | "create_task" =>
      g("title").toList ++ g("taskType").map(TaskType.label).toList ++ g("assignee").map("担当: " + _).toList ++ g("sprint").map(x => if (x == "active") "進行中のスプリント" else x).toList
    case "set_sprint" => g("sprint").map(x => if (x == "active") "進行中のスプリント" else if (x == "backlog") "バックログ" else x).toList
    case "send_email" => g("to").map("宛先: " + _).toList ++ g("subject").toList
    case "notify" => g("message").toList
    case "web_request" => List(g("method").getOrElse("POST") + " " + g("url").getOrElse(""))
    case "set_var" => List(g("name").getOrElse("") + " = " + g("value").getOrElse(""))
    case "for_each" => g("target").map(t => optsFor("foreach").v.find(_.value == t).map(_.label).getOrElse(t)).toList
    case "if" => List(c.downField("condition").focus.flatMap(condRowsOf).fold("（JSON の条件）")((m, rs) => if (rs.isEmpty) "（条件なし）" else condText(m, rs)))
    case "log" => g("message").toList
    case _ => Nil
  }
  parts.mkString(" ・ ").take(120)
}

/** 流れの表示の 1 行（kind: step・branch（枝の見出し）・add（足すボタン））. path は step なら位置、branch・add なら入れ物 */
case class FlowRow(kind: String, depth: Int, path: String, json: Json, label: String)
private def flowOf(list: List[Json], cont: List[String], depth: Int): List[FlowRow] =
  list.zipWithIndex.flatMap { (j, i) =>
    val p = cont :+ i.toString
    def branch(br: String, label: String) = {
      val c = (p :+ br).mkString("/")
      FlowRow("branch", depth + 1, c, Json.Null, label) :: (flowOf(branchOf(j, br), p :+ br, depth + 1) :+ FlowRow("add", depth + 1, c, Json.Null, ""))
    }
    FlowRow("step", depth, p.mkString("/"), j, "") :: (j.hcursor.get[String]("type").getOrElse("") match {
      case "if" => branch("then", "IF 当てはまるとき") ++ branch("else", "ELSE それ以外のとき")
      case "for_each" => branch("actions", "繰り返し（対象のタスクごとに）")
      case _ => Nil
    })
  }
def flowRows(s: State) = computed { flowOf(s.steps.v, Nil, 0) :+ FlowRow("add", 0, "", Json.Null, "") }
def rowStyle(r: FlowRow): String = s"margin-left: ${r.depth * 1.8}rem"
def lineStyle(r: FlowRow): String = s"margin-left: ${r.depth * 1.8 + 1.6}rem"
def cardCls(s: State, key: String): String = if (s.sel.v == key) "card on" else "card"
def stepCls(s: State, r: FlowRow): String = cardCls(s, "a:" + r.path) + (if (r.json.hcursor.get[String]("type").contains("if")) " branchy" else "")
def isAdding(s: State, cont: String) = s.adding.mapC(_.contains(cont))

def startAdd(s: State, cont: String): Unit = s.adding := (if (s.adding.v.contains(cont)) None else Some(cont))
def addStep(s: State, t: String): Unit = if (t.nonEmpty) {
  val cont = contOf(s.adding.v.getOrElse(""))
  val base = Json.obj("type" -> t.asJson).deepMerge(t match {
    case "comment" => Json.obj("text" -> "".asJson)
    case "web_request" => Json.obj("method" -> "POST".asJson)
    case "notify" => Json.obj("users" -> "assignee".asJson)
    case "for_each" => Json.obj("target" -> "subtasks".asJson, "actions" -> Json.arr())
    case "if" => Json.obj("condition" -> Json.obj("all" -> Json.arr(Json.obj("field" -> "task.reporter.name".asJson, "op" -> "empty".asJson))),
      "then" -> Json.arr(), "else" -> Json.arr())
    case _ => Json.obj()
  })
  var at = 0
  s.steps := mapList(s.steps.v, cont, l => { at = l.size; l :+ base })
  s.adding := None
  s.sel := "a:" + (cont :+ at.toString).mkString("/")
}
def moveStep(s: State, path: String, d: Int): Unit = {
  val p = contOf(path)
  val i = p.last.toInt
  var moved = false
  s.steps := mapList(s.steps.v, p.init, l => {
    val j = i + d
    if (j >= 0 && j < l.size) { moved = true; val v = l.toVector; v.updated(i, v(j)).updated(j, v(i)).toList } else l
  })
  if (moved) s.sel := "a:" + (p.init :+ (i + d).toString).mkString("/")
}
def removeStep(s: State, path: String): Unit = {
  val p = contOf(path)
  s.steps := mapList(s.steps.v, p.init, _.patch(p.last.toInt, Nil, 1))
  s.sel := "trigger"
}

// ---- 条件（行: 項目・比較・値. 入れ子などの複雑な条件は JSON で）

val condFields: List[(String, String)] = List(
  "task.status.name" -> "ステータス", "task.status.category" -> "ステータスの区分", "task.assignee.name" -> "担当者", "task.reporter.name" -> "報告者",
  "task.priority" -> "優先度", "task.type" -> "種類", "task.labels" -> "ラベル", "task.title" -> "タイトル", "task.dueDate" -> "期日",
  "task.startDate" -> "開始日", "task.sprint.name" -> "スプリント", "actor.name" -> "操作した人")
def condFieldOpts = computed { condFields.map((k, v) => Opt(k, v)) ++ Store.meta.v.toList.flatMap(_.fields.map(f => Opt(s"task.fields.${f.name}", s"項目: ${f.name}"))) }
val condOps: List[(String, String)] = List(
  "eq" -> "が次と等しい", "neq" -> "が次と等しくない", "contains" -> "が次を含む", "not_contains" -> "が次を含まない", "in" -> "が次のどれか（カンマ区切り）",
  "not_in" -> "が次のどれでもない", "empty" -> "が空", "not_empty" -> "が空でない", "gt" -> "が次より大きい（後）", "gte" -> "が次以上",
  "lt" -> "が次より小さい（前）", "lte" -> "が次以下", "matches" -> "が正規表現に合う", "changed" -> "が変わった")
def noValue(op: String) = Set("empty", "not_empty", "changed")(op)
def condIndexed(s: State) = computed { s.condRows.v.zipWithIndex }
def setRow(s: State, i: Int, f: ((String, String, String)) => (String, String, String)): Unit =
  s.condRows := s.condRows.v.zipWithIndex.map((r, n) => if (n == i) f(r) else r)
def rowShows(s: State, i: Int, which: Int) = computed { s.condRows.v.lift(i).map(r => if (which == 0) r._1 else r._2).getOrElse("") }
/** 条件の行を文にする（「ステータス が「完了」と等しい かつ …」） */
def condText(mode: String, rows: List[(String, String, String)]): String =
  rows.map((f, o, v) => condFields.find(_._1 == f).map(_._2).getOrElse(f.stripPrefix("task.fields.")) + " " +
    condOps.find(_._1 == o).map(_._2).getOrElse(o).replace("次", if (noValue(o)) "" else s"「$v」")).mkString(if (mode == "any") " または " else " かつ ")
def condSummary(s: State) = computed {
  if (s.condComplex.v) "（JSON の条件）"
  else if (s.condRows.v.isEmpty) "条件なし（いつも実行）"
  else condText(s.condMode.v, s.condRows.v)
}

/** 条件の JSON を「すべて／どれか」と行にする（入れ子などで表せなければ None. null は条件なし） */
def condRowsOf(j: Json): Option[(String, List[(String, String, String)])] = {
  def row(x: Json): Option[(String, String, String)] = {
    val c = x.hcursor
    c.get[String]("field").toOption.map(f => (f, c.get[String]("op").getOrElse("eq"),
      c.downField("value").focus.map(v => v.asString.getOrElse(v.noSpaces)).getOrElse("")))
  }
  val c = j.hcursor
  if (j.isNull) Some(("all", Nil))
  else List("all", "any").flatMap(k => c.downField(k).focus.flatMap(_.asArray).map(k -> _.toList)).headOption match {
    case Some((k, xs)) => if (xs.forall(row(_).isDefined)) Some((k, xs.flatMap(row))) else None
    case None => if (c.downField("not").succeeded) None else row(j).map(r => ("all", List(r)))
  }
}
def rowsCond(mode: String, rows: List[(String, String, String)]): Json = Json.obj(mode -> Json.fromValues(rows.filter(_._1.nonEmpty).map(rowJson)))

// ---- 分岐（If）の条件の欄（選んでいる分岐のアクションの condition を直す）
private def ifCond(s: State) = selStep(s).flatMap(_.hcursor.downField("condition").focus).flatMap(condRowsOf)
def ifComplex(s: State) = computed { selStep(s).exists(j => j.hcursor.downField("condition").focus.exists(condRowsOf(_).isEmpty)) }
def ifMode(s: State) = computed { ifCond(s).map(_._1).getOrElse("all") }
def ifRows(s: State) = computed { ifCond(s).map(_._2.zipWithIndex).getOrElse(Nil) }
private def setIf(s: State, f: (String, List[(String, String, String)]) => (String, List[(String, String, String)])): Unit = {
  val (m, rs) = f.tupled(ifCond(s).getOrElse(("all", Nil)))
  updateSel(s)(_.add("condition", rowsCond(m, rs)))
}
def setIfMode(s: State, m: String): Unit = setIf(s, (_, rs) => (m, rs))
def addIfRow(s: State): Unit = setIf(s, (m, rs) => (m, rs :+ (("task.status.name", "eq", ""))))
def removeIfRow(s: State, i: Int): Unit = setIf(s, (m, rs) => (m, rs.patch(i, Nil, 1)))
def setIfRow(s: State, i: Int, f: ((String, String, String)) => (String, String, String)): Unit =
  setIf(s, (m, rs) => (m, rs.zipWithIndex.map((r, n) => if (n == i) f(r) else r)))
def ifRowShows(s: State, i: Int, which: Int) = computed { ifCond(s).flatMap(_._2.lift(i)).map(r => if (which == 0) r._1 else r._2).getOrElse("") }
def ifModeCls(s: State, m: String) = computed { if (ifMode(s).v == m) "chip on" else "chip" }

private def rowJson(r: (String, String, String)): Json =
  Json.obj("field" -> r._1.asJson, "op" -> r._2.asJson).deepMerge(if (noValue(r._2)) Json.obj() else Json.obj("value" -> r._3.asJson))

/** カードの内容を JSON の文字にする（保存・JSON で編集のとき） */
def toText(s: State): Unit = {
  s.actions := Json.fromValues(s.steps.v).spaces2
  if (!s.condComplex.v) {
    val rows = s.condRows.v.filter(_._1.nonEmpty)
    s.condition := (rows match {
      case Nil => ""
      case List(r) => rowJson(r).spaces2
      case rs => Json.obj(s.condMode.v -> Json.fromValues(rs.map(rowJson))).spaces2
    })
  }
}

/** JSON の文字をカードにする（読めなければ JSON のまま） */
def fromText(s: State): Boolean = {
  val acts = parse(s.actions.v).toOption.flatMap(_.asArray).map(_.toList)
  acts.foreach(s.steps := _)
  val cond = if (s.condition.v.trim.isEmpty) Some(Json.Null) else parse(s.condition.v).toOption
  cond.map(condRowsOf) match {
    case Some(Some((m, rs))) => s.condMode := m; s.condRows := rs; s.condComplex := false
    case _ => s.condComplex := true
  }
  acts.isDefined && cond.isDefined
}

def toggleJson(s: State): Unit =
  if (!s.jsonMode.v) { toText(s); s.jsonMode := true }
  else if (fromText(s)) { s.error := ""; s.jsonMode := false; s.sel := "trigger" }
  else s.error := "JSON が正しくないため、カードの表示に戻せません"

/** トリガーのカードの要約 */
def triggerSummary(s: State) = computed {
  val tt = s.ttype.v
  val detail = tt match {
    case "scheduled" =>
      val time = s.time.v
      s.freq.v match {
        case "daily" => s"毎日 $time"
        case "weekdays" => s"平日 $time"
        case "weekly" => "毎週 " + dayNames.filter(d => s.days.v(d._1)).map(_._2).mkString("・") + s" $time"
        case "monthly" if s.monthly.v == "weekday" => nthOpts.find(_._1 == s.nth.v).map(_._2).getOrElse("") + dayNames.find(_._1.toString == s.wday.v).map(_._2).getOrElse("") + s"曜日 $time"
        case "monthly" => (if (s.dom.v == "31") "毎月 末日" else s"毎月 ${s.dom.v} 日") + s" $time"
        case _ => s"${s.every.v} ${units.find(_._1 == s.unit.v).map(_._2).getOrElse("")}ごと"
      }
    case "status_changed" => List(Option(s.from.v).filter(_.nonEmpty).map(_ + " から"), Option(s.to.v).filter(_.nonEmpty).map(_ + " へ")).flatten.mkString(" ")
    case "task_updated" => Option(s.fields.v).filter(_.nonEmpty).map("項目: " + _).getOrElse("")
    case _ => ""
  }
  detail
}
def triggerIcon(s: State) = computed { s.ttype.v match { case "scheduled" => "📅"; case "manual" => "👆"; case "incoming_webhook" => "📨"; case _ => "⚡" } }

def isType(s: State, t: String) = s.ttype.mapC(_ == t)
def members = Store.meta.mapC(_.map(_.members.map(_.user)).getOrElse(Nil))
def runClass(r: RunDto): String = r.status match { case "success" => "badge cat-done"; case "error" => "badge cat-waiting"; case _ => "badge" }
def logText(r: RunDto): String = r.log.asArray.toList.flatten.map(l => l.hcursor.get[String]("message").getOrElse("")).mkString(" / ")
</script>

<template>
  <section>
    <div class="row"><h2>自動化</h2><span class="grow"></span><button v-if="Store.isProjectAdmin" class="primary small" @click="edit(s, None)">＋ ルールを作成</button></div>
    <p class="muted small">イベントや時刻をきっかけに、条件に合えばアクション（項目の変更・コメント・通知・メール・Web API の呼び出し・条件分岐など）を実行します。
      アクションは「実行するユーザー」の権限で行われます（未指定なら、最後にトリガー・アクションを保存した人）。ほかの人が実行ユーザーのルールのトリガー・アクションを変えると、実行ユーザーは保存した人になります。実行に失敗すると、ルールの作成者に通知します（失敗が続いている間は最初の 1 回だけ）。</p>
    <div class="table-wrap">
      <table class="list">
        <thead><tr><th>名前</th><th>トリガー</th><th>有効</th><th>前回の定期実行</th><th>次回の実行</th><th></th></tr></thead>
        <tbody>
          <tr v-for="r in s.rules" :key="r.id">
            <td>{{ r.name }}<div v-if="r.incomingUrl.isDefined" class="small"><a href="#" @click.prevent='Dom.copy(r.incomingUrl.getOrElse(""), "URL をコピーしました")'>受信 URL をコピー</a></div></td>
            <td class="small">{{ triggerLabel(r.trigger.hcursor.get[String]("type").getOrElse("")) }}</td>
            <td><input type="checkbox" :checked="r.enabled" :disabled="Store.isProjectAdmin.mapC(!_)" @change="toggle(s, r)"></td>
            <td class="small muted">{{ r.lastRunAt.map(Fmt.ago).getOrElse("") }}</td>
            <td class="small muted">{{ ruleNext(r) }}</td>
            <td class="nowrap"><button v-if="Store.isProjectAdmin.mapC(_ && isScheduled(r))" class="ghost small" title="時刻を待たずに 1 回実行します（前回の実行・回数は変わりません）" @click="runNow(s, r)">今すぐ実行</button><button v-if="Store.isProjectAdmin" class="ghost small" @click="edit(s, Some(r))">編集</button><button v-if="Store.isProjectAdmin" class="ghost small" @click="remove(s, r)">削除</button></td>
          </tr>
          <tr v-if="s.rules.mapC(_.isEmpty)"><td colspan="6" class="muted">ルールはありません</td></tr>
        </tbody>
      </table>
    </div>
    <h3>実行結果 <button class="ghost small" @click="load(s)">更新</button></h3>
    <div class="table-wrap">
      <table class="list">
        <tbody>
          <tr v-for="r in s.runs" :key="r.id">
            <td class="small nowrap">{{ Fmt.dateTime(r.startedAt) }}</td><td class="small">{{ r.ruleName }}</td>
            <td class="key">{{ r.taskKey.getOrElse("") }}</td><td><span :class="runClass(r)">{{ r.status }}</span></td><td class="small muted">{{ logText(r) }}</td>
          </tr>
          <tr v-if="s.runs.mapC(_.isEmpty)"><td class="muted">まだ実行されていません</td></tr>
        </tbody>
      </table>
    </div>

    <Modal v-if="s.editing.mapC(_.isDefined)" :onClose="_ => s.editing := None" :wide="true">
      <form @submit.prevent="save(s)" class="rule-form">
          <div class="row">
            <h2 class="grow">自動化のルール</h2>
            <label class="small"><input type="checkbox" v-model="s.enabled"> 有効</label>
            <button type="button" class="ghost small" data-testid="json-toggle" @click="toggleJson(s)">{{ s.jsonMode.mapC(j => if (j) "カードで編集" else "JSON で編集") }}</button>
          </div>
          <div class="row">
            <label class="field grow"><span>名前</span><input type="text" v-model="s.name" data-testid="rule-name"></label>
            <div class="field"><span>テンプレート</span>
              <Combo :options="Opt.names(templates.map(_._1))" :keep="false" placeholder="（選ぶと入力されます）" :onChange="v => applyTemplateName(s, v)" />
            </div>
          </div>

          <div v-if="s.jsonMode.mapC(!_)" class="builder">
            <div class="flow" data-testid="flow">
              <div :class='cardCls(s, "trigger")' data-testid="card-trigger" @click='s.sel := "trigger"'>
                <span class="ico">{{ triggerIcon(s) }}</span>
                <div class="grow"><div class="ttl">{{ triggerLabel(s.ttype.v) }}</div><div class="sub">{{ triggerSummary(s) }}</div></div>
              </div>
              <div class="line"></div>
              <div :class='cardCls(s, "cond")' data-testid="card-cond" @click='s.sel := "cond"'>
                <span class="ico">🔍</span>
                <div class="grow"><div class="ttl">条件</div><div class="sub">{{ condSummary(s) }}</div></div>
              </div>
              <div class="line"></div>
              <template v-for="r in flowRows(s)" :key='r.kind + ":" + r.path'>
                <template v-if='r.kind == "step"'>
                  <div :class="stepCls(s, r)" :style="rowStyle(r)" data-testid="card-step" @click='s.sel := "a:" + r.path'>
                    <span class="ico">{{ stepIcon(r.json) }}</span>
                    <div class="grow"><div class="ttl">{{ stepTitle(r.json) }}</div><div class="sub">{{ stepSummary(r.json) }}</div></div>
                    <div class="ops">
                      <button type="button" class="ghost small" title="上へ" @click.stop="moveStep(s, r.path, -1)">↑</button>
                      <button type="button" class="ghost small" title="下へ" @click.stop="moveStep(s, r.path, 1)">↓</button>
                      <button type="button" class="ghost small" title="削除" @click.stop="removeStep(s, r.path)">✕</button>
                    </div>
                  </div>
                  <div class="line" :style="lineStyle(r)"></div>
                </template>
                <div v-if='r.kind == "branch"' class="branch" :style="rowStyle(r)"><span class="pill">{{ r.label }}</span></div>
                <template v-if='r.kind == "add"'>
                  <div class="addrow" :style="rowStyle(r)">
                    <button type="button" class="add" data-testid="add-step" :title='if (r.depth == 0) "アクションを足す" else "この枝にアクションを足す"' @click="startAdd(s, r.path)">{{ if (r.depth == 0) "＋ アクションを足す" else "＋" }}</button>
                    <div v-if="isAdding(s, r.path)" class="picker">
                      <Combo :options="actionTypeOpts" :keep="false" placeholder="アクションを選ぶ…" :onChange="v => addStep(s, v)" />
                    </div>
                  </div>
                  <div v-if="r.depth > 0" class="line" :style="lineStyle(r)"></div>
                </template>
              </template>
            </div>

            <div class="side panel">
              <template v-if='s.sel.mapC(_ == "trigger")'>
                <h3>トリガー（いつ動かすか）</h3>
                <div class="field"><span>きっかけ</span><Combo :bind="Some(s.ttype)" :options="Opt.of(triggerTypes)" /></div>
          <div v-if='isType(s, "status_changed")' class="row">
                  <label class="field grow"><span>変更前（ステータス名かカテゴリ。カンマ区切り。空ならどれでも）</span><input type="text" v-model="s.from"></label>
                  <label class="field grow"><span>変更後</span><input type="text" v-model="s.to" placeholder="完了"></label>
                </div>
                <label v-if='isType(s, "task_updated")' class="field"><span>対象のフィールド（statusId, assigneeId, dueDate, labelIds, fields など。空ならどれでも）</span><input type="text" v-model="s.fields"></label>
                <div v-if='isType(s, "scheduled")' class="sched panel" data-testid="schedule">
                  <div class="row">
                    <div class="field"><span>頻度</span><Combo :bind="Some(s.freq)" :options="Opt.of(freqs)" /></div>
                    <template v-if='s.freq.mapC(_ == "custom")'>
                      <label class="field"><span>繰り返しの間隔</span><input type="number" min="1" class="num" v-model="s.every" data-testid="sched-every"></label>
                      <div class="field"><span>単位</span><Combo :bind="Some(s.unit)" :options="Opt.of(units)" /></div>
                    </template>
                  </div>
                  <div v-if="showDays(s)" class="field"><span>曜日</span>
                    <div class="days"><button v-for="d in dayNames" type="button" :class="dayCls(s, d._1)" @click="toggleDay(s, d._1)">{{ d._2 }}</button></div>
                  </div>
                  <div v-if="showMonthly(s)" class="row">
                    <div class="field"><span>毎月のパターン</span><Combo :bind="Some(s.monthly)" :options="Opt.of(monthlyOpts)" /></div>
                    <label v-if='s.monthly.mapC(_ == "day")' class="field"><span>日付（ない月は末日）</span><input type="number" min="1" max="31" class="num" v-model="s.dom"></label>
                    <template v-if='s.monthly.mapC(_ == "weekday")'>
                      <div class="field"><span>週</span><Combo :bind="Some(s.nth)" :options="Opt.of(nthOpts)" /></div>
                      <div class="field"><span>曜日</span><Combo :bind="Some(s.wday)" :options="Opt.of(dayNames.map((k, v) => (k.toString, v + &quot;曜日&quot;)))" /></div>
                    </template>
                  </div>
                  <div class="row">
                    <label v-if="showTime(s)" class="field"><span>実行する時刻</span><input type="time" v-model="s.time"></label>
                    <div class="field grow"><span>タイムゾーン</span><Combo :bind="Some(s.zone)" :options="Opt.names(zones)" /></div>
                  </div>
                  <div class="row">
                    <div class="field"><span>終了日</span><Combo :bind="Some(s.endMode)" :options="Opt.of(endOpts)" /></div>
                    <label v-if='s.endMode.mapC(_ == "date")' class="field"><span>この日まで</span><input type="date" v-model="s.endDate"></label>
                    <label v-if='s.endMode.mapC(_ == "count")' class="field"><span>実行する回数</span><input type="number" min="1" class="num" v-model="s.maxRuns"></label>
                    <label class="field"><span>開始日時（任意。この日時より前は動かない）</span><input type="datetime-local" v-model="s.start"></label>
                  </div>
                  <p class="small"><b>次回の実行:</b> <span data-testid="sched-next">{{ nextText(s) }}</span>
                    <a v-if="previewRuns(s).mapC(_.size > 1)" href="#" @click.prevent="s.showRuns := !s.showRuns.v">次の {{ previewRuns(s).mapC(_.size.toString) }} 回</a></p>
                  <ol v-if="s.showRuns" class="small runs" data-testid="sched-runs"><li v-for="t in previewRuns(s)">{{ t }}</li></ol>
                  <label class="field"><span>対象のタスク（検索条件。一致したタスクごとにアクションを実行。空ならタスクなしで1回）</span><input type="text" v-model="s.query" placeholder="is:overdue"></label>
                </div>
                <label v-if='isType(s, "incoming_webhook")' class="field"><span>対象のタスク（検索条件。本文に taskKey があればそのタスク。保存後に受信 URL が発行されます）</span><input type="text" v-model="s.query"></label>
              </template>

              <template v-if='s.sel.mapC(_ == "cond")'>
                <h3>条件（当てはまるときだけ動かす）</h3>
                <template v-if="s.condComplex.mapC(!_)">
                  <div class="row small">
                    <label><input type="radio" name="condmode" :checked='s.condMode.mapC(_ == "all")' @change='s.condMode := "all"'> すべて満たす</label>
                    <label><input type="radio" name="condmode" :checked='s.condMode.mapC(_ == "any")' @change='s.condMode := "any"'> どれかを満たす</label>
                  </div>
                  <div v-for="r in condIndexed(s)" :key="r._2" class="cond-row" data-testid="cond-row">
                    <Combo :live="Some(condFieldOpts)" :shows="Some(rowShows(s, r._2, 0))" :small="true" placeholder="項目" :onChange="v => setRow(s, r._2, x => (v, x._2, x._3))" />
                    <Combo :options="Opt.of(condOps)" :shows="Some(rowShows(s, r._2, 1))" :small="true" :onChange="v => setRow(s, r._2, x => (x._1, v, x._3))" />
                    <input v-if="noValue(r._1._2) == false" type="text" class="small grow" :value="r._1._3" placeholder="値（差し込みの値も可）" @change="setRow(s, r._2, x => (x._1, x._2, Dom.value(event)))">
                    <button type="button" class="ghost small" title="削除" @click="s.condRows := s.condRows.v.patch(r._2, Nil, 1)">✕</button>
                  </div>
                  <button type="button" class="small" data-testid="add-cond" @click='s.condRows := s.condRows.v :+ (("task.status.name", "eq", ""))'>＋ 条件を足す</button>
                  <p class="muted small">条件がなければ、いつも動きます。入れ子の条件は「JSON で編集」で書けます。</p>
                </template>
                <template v-if="s.condComplex">
                  <label class="field"><span>条件（JSON）</span><textarea class="code small-code" v-model="s.condition"></textarea></label>
                  <button type="button" class="small" @click='s.condition := ""; s.condRows := Nil; s.condComplex := false'>条件を消してカードで作り直す</button>
                </template>
              </template>

              <template v-if='s.sel.mapC(_.startsWith("a:"))'>
                <h3>{{ selTitle(s) }}</h3>
                <template v-if="isIfSel(s)">
                  <p class="muted small">条件に当てはまれば「IF」の枝のアクションを、当てはまらなければ「ELSE」の枝のアクションを実行します。枝の中の「＋」でアクションを足します。</p>
                  <template v-if="ifComplex(s).mapC(!_)">
                    <span class="small">次の場合に IF の枝を実行…</span>
                    <div class="row">
                      <button type="button" :class='ifModeCls(s, "all")' data-testid="if-all" @click='setIfMode(s, "all")'>すべての条件が一致する</button>
                      <button type="button" :class='ifModeCls(s, "any")' data-testid="if-any" @click='setIfMode(s, "any")'>少なくとも 1 つの条件が一致する</button>
                    </div>
                    <div v-for="x in ifRows(s)" :key="x._2" class="cond-row" data-testid="if-row">
                      <Combo :live="Some(condFieldOpts)" :shows="Some(ifRowShows(s, x._2, 0))" :small="true" placeholder="項目" :onChange="v => setIfRow(s, x._2, y => (v, y._2, y._3))" />
                      <Combo :options="Opt.of(condOps)" :shows="Some(ifRowShows(s, x._2, 1))" :small="true" :onChange="v => setIfRow(s, x._2, y => (y._1, v, y._3))" />
                      <input v-if="noValue(x._1._2) == false" type="text" class="small grow" :value="x._1._3" placeholder="値（差し込みの値も可）" @change="setIfRow(s, x._2, y => (y._1, y._2, Dom.value(event)))">
                      <button type="button" class="ghost small" title="削除" @click="removeIfRow(s, x._2)">✕</button>
                    </div>
                    <button type="button" class="small" data-testid="add-if-row" @click="addIfRow(s)">＋ 条件を足す</button>
                  </template>
                  <label v-if="ifComplex(s)" class="field"><span>条件（JSON）</span>
                    <textarea class="code small-code" :value='stepJsonText(s, "condition")' @change='setStepJson(s, "condition", Dom.value(event))'></textarea></label>
                </template>
                <div v-for="f in fieldsOf(s)" :key="f.key" class="field">
                  <span>{{ f.label }}</span>
                  <div v-if='f.kind == "text"' class="textrow">
                    <input type="text" class="grow" :value="stepStr(s, f.key)" :placeholder="f.hint" :data-testid='"f-" + f.key' @change="setStep(s, f.key, Dom.value(event))">
                    <Combo :options="smartOpts" :keep="false" :small="true" placeholder="{ }" :onChange="v => appendStep(s, f.key, v)" />
                  </div>
                  <template v-if='f.kind == "textarea"'>
                    <textarea class="desc" :value="stepStr(s, f.key)" :data-testid='"f-" + f.key' @change="setStep(s, f.key, Dom.value(event))"></textarea>
                    <div class="row"><Combo :options="smartOpts" :keep="false" :small="true" placeholder="{ } 値を差し込む" :onChange="v => appendStep(s, f.key, v)" /></div>
                  </template>
                  <textarea v-if='f.kind == "json"' class="code small-code" :value="stepJsonText(s, f.key)" @change="setStepJson(s, f.key, Dom.value(event))"></textarea>
                  <Combo v-if='Set("text", "textarea", "json")(f.kind) == false' :live="Some(optsFor(f.kind))" :shows="Some(stepShows(s, f))"
                    :clearLabel="clearLabelFor(f.kind)" :onChange="v => setStep(s, f.key, v)" />
                  <small v-if='f.hint.nonEmpty && f.kind != "text"' class="muted">{{ f.hint }}</small>
                </div>
              </template>
              <p class="small"><a href="#" @click.prevent="s.help := !s.help.v">差し込みの値・書き方の説明</a></p>
          <div v-if="s.help" class="panel small help">
                <p><b>条件</b>: <code>{"field": "パス", "op": "比較", "value": "値"}</code>、<code>{"all": [...]}</code>、<code>{"any": [...]}</code>、<code>{"not": {...}}</code>。
                  比較は eq / neq / contains / not_contains / in / not_in / empty / not_empty / gt / gte / lt / lte / matches（正規表現）/ changed。</p>
                <p><b>差し込みの値</b>: <code>&#123;&#123;task.key&#125;&#125;</code> <code>&#123;&#123;task.title&#125;&#125;</code> <code>&#123;&#123;task.status.name&#125;&#125;</code>
                  <code>&#123;&#123;task.assignee.name&#125;&#125;</code> <code>&#123;&#123;task.labels&#125;&#125;</code> <code>&#123;&#123;task.fields.名前&#125;&#125;</code>
                  <code>&#123;&#123;task.url&#125;&#125;</code> <code>&#123;&#123;actor.name&#125;&#125;</code> <code>&#123;&#123;today+7&#125;&#125;</code>（日。<code>today+1m</code> は 1 か月後、w は週、y は年）
                  <code>&#123;&#123;webhookData.xxx&#125;&#125;</code> <code>&#123;&#123;res.body.xxx&#125;&#125;</code>（Web リクエストの結果）。
                  <code>&#123;&#123;値 | default:なし&#125;&#125;</code> のように既定値、<code>&#123;&#123;today+1 | date:yyyy-MM&#125;&#125;</code> のように日付の書式も書けます。</p>
                <p><b>アクション</b>: set_field（field, value）/ transition（status）/ assign（user: reporter・actor・名前・メール・空で解除）/ add_label・remove_label（label）/
                  add_watcher（user）/ comment（text、Markdown）/ create_subtask（title, assignee, description）/ create_task（title, projectKey, assignee, status, sprint: active・backlog・名前, taskType, priority, description, markup: jira で説明を Jira の記法として読む）/
                  set_sprint（sprint: active・backlog・名前）/ send_email（to, subject, body）/ notify（users: assignee,reporter,watchers / message）/
                  web_request（method, url, headers, body, saveAs）/ set_var（name, value）/ if（condition, then, else）/ for_each（target: subtasks・parent・linked, actions）/
                  log（message）</p>
              </div>
            </div>
          </div>

          <template v-if="s.jsonMode">
            <div class="field"><span>トリガー</span><Combo :bind="Some(s.ttype)" :options="Opt.of(triggerTypes)" /></div>
          <div v-if='isType(s, "status_changed")' class="row">
            <label class="field grow"><span>変更前（ステータス名かカテゴリ。カンマ区切り。空ならどれでも）</span><input type="text" v-model="s.from"></label>
            <label class="field grow"><span>変更後</span><input type="text" v-model="s.to" placeholder="完了"></label>
          </div>
          <label v-if='isType(s, "task_updated")' class="field"><span>対象のフィールド（statusId, assigneeId, dueDate, labelIds, fields など。空ならどれでも）</span><input type="text" v-model="s.fields"></label>
          <div v-if='isType(s, "scheduled")' class="sched panel" data-testid="schedule">
            <div class="row">
              <div class="field"><span>頻度</span><Combo :bind="Some(s.freq)" :options="Opt.of(freqs)" /></div>
              <template v-if='s.freq.mapC(_ == "custom")'>
                <label class="field"><span>繰り返しの間隔</span><input type="number" min="1" class="num" v-model="s.every" data-testid="sched-every"></label>
                <div class="field"><span>単位</span><Combo :bind="Some(s.unit)" :options="Opt.of(units)" /></div>
              </template>
            </div>
            <div v-if="showDays(s)" class="field"><span>曜日</span>
              <div class="days"><button v-for="d in dayNames" type="button" :class="dayCls(s, d._1)" @click="toggleDay(s, d._1)">{{ d._2 }}</button></div>
            </div>
            <div v-if="showMonthly(s)" class="row">
              <div class="field"><span>毎月のパターン</span><Combo :bind="Some(s.monthly)" :options="Opt.of(monthlyOpts)" /></div>
              <label v-if='s.monthly.mapC(_ == "day")' class="field"><span>日付（ない月は末日）</span><input type="number" min="1" max="31" class="num" v-model="s.dom"></label>
              <template v-if='s.monthly.mapC(_ == "weekday")'>
                <div class="field"><span>週</span><Combo :bind="Some(s.nth)" :options="Opt.of(nthOpts)" /></div>
                <div class="field"><span>曜日</span><Combo :bind="Some(s.wday)" :options="Opt.of(dayNames.map((k, v) => (k.toString, v + &quot;曜日&quot;)))" /></div>
              </template>
            </div>
            <div class="row">
              <label v-if="showTime(s)" class="field"><span>実行する時刻</span><input type="time" v-model="s.time"></label>
              <div class="field grow"><span>タイムゾーン</span><Combo :bind="Some(s.zone)" :options="Opt.names(zones)" /></div>
            </div>
            <div class="row">
              <div class="field"><span>終了日</span><Combo :bind="Some(s.endMode)" :options="Opt.of(endOpts)" /></div>
              <label v-if='s.endMode.mapC(_ == "date")' class="field"><span>この日まで</span><input type="date" v-model="s.endDate"></label>
              <label v-if='s.endMode.mapC(_ == "count")' class="field"><span>実行する回数</span><input type="number" min="1" class="num" v-model="s.maxRuns"></label>
              <label class="field"><span>開始日時（任意。この日時より前は動かない）</span><input type="datetime-local" v-model="s.start"></label>
            </div>
            <p class="small"><b>次回の実行:</b> <span data-testid="sched-next">{{ nextText(s) }}</span>
              <a v-if="previewRuns(s).mapC(_.size > 1)" href="#" @click.prevent="s.showRuns := !s.showRuns.v">次の {{ previewRuns(s).mapC(_.size.toString) }} 回</a></p>
            <ol v-if="s.showRuns" class="small runs" data-testid="sched-runs"><li v-for="t in previewRuns(s)">{{ t }}</li></ol>
            <label class="field"><span>対象のタスク（検索条件。一致したタスクごとにアクションを実行。空ならタスクなしで1回）</span><input type="text" v-model="s.query" placeholder="is:overdue"></label>
          </div>
          <label v-if='isType(s, "incoming_webhook")' class="field"><span>対象のタスク（検索条件。本文に taskKey があればそのタスク。保存後に受信 URL が発行されます）</span><input type="text" v-model="s.query"></label>
            <label class="field"><span>条件（JSON、任意） <a href="#" @click.prevent="s.help := !s.help.v">書き方</a></span><textarea class="code small-code" v-model="s.condition"></textarea></label>
          <div v-if="s.help" class="panel small help">
            <p><b>条件</b>: <code>{"field": "パス", "op": "比較", "value": "値"}</code>、<code>{"all": [...]}</code>、<code>{"any": [...]}</code>、<code>{"not": {...}}</code>。
              比較は eq / neq / contains / not_contains / in / not_in / empty / not_empty / gt / gte / lt / lte / matches（正規表現）/ changed。</p>
            <p><b>差し込みの値</b>: <code>&#123;&#123;task.key&#125;&#125;</code> <code>&#123;&#123;task.title&#125;&#125;</code> <code>&#123;&#123;task.status.name&#125;&#125;</code>
              <code>&#123;&#123;task.assignee.name&#125;&#125;</code> <code>&#123;&#123;task.labels&#125;&#125;</code> <code>&#123;&#123;task.fields.名前&#125;&#125;</code>
              <code>&#123;&#123;task.url&#125;&#125;</code> <code>&#123;&#123;actor.name&#125;&#125;</code> <code>&#123;&#123;today+7&#125;&#125;</code>（日。<code>today+1m</code> は 1 か月後、w は週、y は年）
              <code>&#123;&#123;webhookData.xxx&#125;&#125;</code> <code>&#123;&#123;res.body.xxx&#125;&#125;</code>（Web リクエストの結果）。
              <code>&#123;&#123;値 | default:なし&#125;&#125;</code> のように既定値、<code>&#123;&#123;today+1 | date:yyyy-MM&#125;&#125;</code> のように日付の書式も書けます。</p>
            <p><b>アクション</b>: set_field（field, value）/ transition（status）/ assign（user: reporter・actor・名前・メール・空で解除）/ add_label・remove_label（label）/
              add_watcher（user）/ comment（text、Markdown）/ create_subtask（title, assignee, description）/ create_task（title, projectKey, assignee, status, sprint: active・backlog・名前, taskType, priority, description, markup: jira で説明を Jira の記法として読む）/
              set_sprint（sprint: active・backlog・名前）/ send_email（to, subject, body）/ notify（users: assignee,reporter,watchers / message）/
              web_request（method, url, headers, body, saveAs）/ set_var（name, value）/ if（condition, then, else）/ for_each（target: subtasks・parent・linked, actions）/
              log（message）</p>
          </div>
            <label class="field"><span>アクション（JSON の配列）</span><textarea class="code" v-model="s.actions"></textarea></label>
          </template>

          <div class="field"><span>実行するユーザー</span>
            <Combo :bind="Some(s.runAs)" :live="Some(members.mapC(Opts.users))" clearLabel="最後に保存した人" /></div>
          <p v-if="s.error.mapC(_.nonEmpty)" class="error">{{ s.error }}</p>
          <div class="actions"><button type="button" @click="s.editing := None">キャンセル</button><button type="submit" class="primary">保存</button></div>
        </form>
    </Modal>
  </section>
</template>

<style scoped>
.small-code { min-height: 4rem; }
.sched { display: flex; flex-direction: column; gap: .4rem; }
.sched .num { width: 6rem; }
.days { display: flex; gap: 4px; }
.day { min-width: 2.4rem; }
.day.on { background: var(--accent-weak); border-color: var(--accent); color: var(--accent); }
.runs { margin: 0 0 0 1.4rem; }
/* カード式の編集: 左にトリガー・条件・アクションのカード、右に選んだカードの設定 */
.builder { display: grid; grid-template-columns: minmax(260px, 1fr) minmax(320px, 1.3fr); gap: 1rem; align-items: start; }
@media (max-width: 860px) { .builder { grid-template-columns: 1fr; } }
.flow { display: flex; flex-direction: column; align-items: stretch; }
.card { display: flex; gap: .6rem; align-items: center; padding: .7rem .8rem; border: 1px solid var(--line); border-radius: 10px; background: var(--bg); cursor: pointer; }
.card:hover { border-color: var(--accent); }
.card.on { border-color: var(--accent); box-shadow: 0 0 0 2px var(--accent-weak); }
.card .ico { width: 2rem; height: 2rem; display: inline-flex; align-items: center; justify-content: center; border-radius: 8px; background: var(--accent-weak); flex: none; }
.card .ttl { font-weight: 600; }
.card .sub { font-size: .82rem; color: var(--muted); overflow: hidden; text-overflow: ellipsis; display: -webkit-box; -webkit-line-clamp: 2; -webkit-box-orient: vertical; }
.card .ops { display: flex; gap: 2px; opacity: .5; }
.card:hover .ops, .card.on .ops { opacity: 1; }
.line { width: 2px; height: 14px; background: var(--line); margin-left: 1.6rem; }
.branch { display: flex; align-items: center; gap: .4rem; padding: .1rem 0 .3rem 1.2rem; border-left: 2px solid var(--line); margin-top: .1rem; }
.pill { font-size: .72rem; font-weight: 600; padding: 1px 8px; border-radius: 999px; background: var(--hover, #eef2f7); color: var(--muted); letter-spacing: .02em; }
.addrow { display: flex; flex-direction: column; align-items: flex-start; }
.card.branchy .ico { background: #fff4d6; }
.chip { border-radius: 8px; }
.chip.on { background: var(--accent-weak); border-color: var(--accent); color: var(--accent); }
.add { align-self: flex-start; border-style: dashed; }
.picker { margin-top: .4rem; }
.side { display: flex; flex-direction: column; gap: .5rem; position: sticky; top: 0; }
.side h3 { margin: 0; }
.cond-row { display: flex; gap: .3rem; align-items: center; flex-wrap: wrap; }
.desc { min-height: 9rem; }
.textrow { display: flex; gap: .3rem; align-items: center; }
.textrow input { flex: 1; min-width: 0; }
.textrow > :last-child { flex: none; width: 4.5rem; }
.help code { font-size: .78rem; }
</style>
