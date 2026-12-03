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
                 // 定期トリガーのスケジュール（Jira の自動化と同じ項目）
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
                 help: RV[Boolean] = RV(false))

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

def isType(s: State, t: String) = s.ttype.mapC(_ == t)
def members = Store.meta.mapC(_.map(_.members.map(_.user)).getOrElse(Nil))
def runClass(r: RunDto): String = r.status match { case "success" => "badge cat-done"; case "error" => "badge cat-waiting"; case _ => "badge" }
def logText(r: RunDto): String = r.log.asArray.toList.flatten.map(l => l.hcursor.get[String]("message").getOrElse("")).mkString(" / ")
</script>

<template>
  <section>
    <div class="row"><h2>自動化</h2><span class="grow"></span><button v-if="Store.isProjectAdmin" class="primary small" @click="edit(s, None)">＋ ルールを作成</button></div>
    <p class="muted small">イベントや時刻をきっかけに、条件に合えばアクション（項目の変更・コメント・通知・メール・Web API の呼び出し・条件分岐など）を実行します。
      アクションは「実行するユーザー」の権限で行われます（未指定ならルールの作成者）。実行に失敗すると、ルールの作成者に通知します（失敗が続いている間は最初の 1 回だけ）。</p>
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
      <form @submit.prevent="save(s)">
          <h2>自動化のルール</h2>
          <div class="row">
            <label class="field grow"><span>名前</span><input type="text" v-model="s.name"></label>
            <div class="field"><span>テンプレート</span>
              <Combo :options="Opt.names(templates.map(_._1))" :keep="false" placeholder="（選ぶと入力されます）" :onChange="v => applyTemplateName(s, v)" />
            </div>
          </div>
          <label class="small"><input type="checkbox" v-model="s.enabled"> 有効</label>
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
          <label class="field"><span>条件（JSON、任意） <a href="#" @click.prevent="s.help := !s.help.v">書き方</a></span><textarea class="code small-code" v-model="s.condition" placeholder='{"field": "task.labels", "op": "contains", "value": "バグ"}'></textarea></label>
          <div v-if="s.help" class="panel small help">
            <p><b>条件</b>: <code>{"field": "パス", "op": "比較", "value": "値"}</code>、<code>{"all": [...]}</code>、<code>{"any": [...]}</code>、<code>{"not": {...}}</code>。
              比較は eq / neq / contains / not_contains / in / not_in / empty / not_empty / gt / gte / lt / lte / matches（正規表現）/ changed。</p>
            <p><b>スマート値</b>: <code>&#123;&#123;task.key&#125;&#125;</code> <code>&#123;&#123;task.title&#125;&#125;</code> <code>&#123;&#123;task.status.name&#125;&#125;</code>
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
          <div class="field"><span>実行するユーザー</span>
            <Combo :bind="Some(s.runAs)" :live="Some(members.mapC(Opts.users))" clearLabel="ルールの作成者" /></div>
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
.help code { font-size: .78rem; }
</style>
