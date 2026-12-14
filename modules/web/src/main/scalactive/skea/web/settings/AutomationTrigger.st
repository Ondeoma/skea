<script lang="scala">
import skea.web.*
import skea.web.parts.*
import io.circe.Json
import io.circe.syntax.*
import skea.shared.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js

// 自動化のルールのトリガー（いつ動かすか）の編集. カードの編集と JSON の編集の両方で使う
// label は種類の欄の見出し（カードでは「きっかけ」、JSON では「トリガー」）
case class Props(s: Automations.State, label: String)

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
def loadSchedule(s: Automations.State, t: io.circe.ACursor): Unit = {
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

def schedule(s: Automations.State): Json = {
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

def scheduleText(s: Automations.State) = computed { if (s.ttype.v == "scheduled") schedule(s).noSpaces else "" }

def refreshPreview(s: Automations.State): Unit =
  if (s.ttype.v != "scheduled" || s.editing.v.isEmpty) s.preview := None
  else {
    val req = SchedulePreviewReq(schedule(s), s.editing.v.flatten.map(_.id))
    Api.post[SchedulePreviewDto](s"/api/projects/${Store.pid}/automations/schedule-preview", req.asJson).foreach(s.preview := Some(_))
  }

def showDays(s: Automations.State) = computed { s.freq.v == "weekly" || (s.freq.v == "custom" && s.unit.v == "week") }
def showMonthly(s: Automations.State) = computed { s.freq.v == "monthly" || (s.freq.v == "custom" && s.unit.v == "month") }
def showTime(s: Automations.State) = computed { !(s.freq.v == "custom" && (s.unit.v == "minute" || s.unit.v == "hour")) }
def toggleDay(s: Automations.State, d: Int): Unit = s.days := (if (s.days.v(d)) s.days.v - d else s.days.v + d)
def dayCls(s: Automations.State, d: Int): String = if (s.days.v(d)) "day on" else "day"

/** 実行の日時（スケジュールのタイムゾーンで. 曜日つき） */
def runText(t: Timestamp, zone: String): String =
  t.toDate.asInstanceOf[js.Dynamic].toLocaleString("ja-JP", js.Dynamic.literal(
    "timeZone" -> zone, "year" -> "numeric", "month" -> "2-digit", "day" -> "2-digit", "weekday" -> "short",
    "hour" -> "2-digit", "minute" -> "2-digit")).asInstanceOf[String]
def nextText(s: Automations.State) = computed {
  s.preview.v match {
    case None => ""
    case Some(p) if p.error.isDefined => p.error.get
    case Some(p) => p.runs.headOption.fold("（この先は実行されません）")(t => s"${runText(t, p.zone)}（${p.zone}）")
  }
}
def previewRuns(s: Automations.State) = computed { s.preview.v.toList.flatMap(p => p.runs.map(t => runText(t, p.zone))) }

/** トリガーのカードの要約 */
def triggerSummary(s: Automations.State) = computed {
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
def triggerIcon(s: Automations.State) = computed { s.ttype.v match { case "scheduled" => "📅"; case "manual" => "👆"; case "incoming_webhook" => "📨"; case _ => "⚡" } }

def isType(s: Automations.State, t: String) = s.ttype.mapC(_ == t)
</script>

<template>
  <div class="part">
    <div class="field"><span>{{ props.label }}</span><Combo :bind="Some(props.s.ttype)" :options="Opt.of(triggerTypes)" /></div>
    <div v-if='isType(props.s, "status_changed")' class="row">
      <label class="field grow"><span>変更前（ステータス名かカテゴリ。カンマ区切り。空ならどれでも）</span><input type="text" v-model="props.s.from"></label>
      <label class="field grow"><span>変更後</span><input type="text" v-model="props.s.to" placeholder="完了"></label>
    </div>
    <label v-if='isType(props.s, "task_updated")' class="field"><span>対象のフィールド（statusId, assigneeId, dueDate, labelIds, fields など。空ならどれでも）</span><input type="text" v-model="props.s.fields"></label>
    <div v-if='isType(props.s, "scheduled")' class="sched panel" data-testid="schedule">
      <div class="row">
        <div class="field"><span>頻度</span><Combo :bind="Some(props.s.freq)" :options="Opt.of(freqs)" /></div>
        <template v-if='props.s.freq.mapC(_ == "custom")'>
          <label class="field"><span>繰り返しの間隔</span><input type="number" min="1" class="num" v-model="props.s.every" data-testid="sched-every"></label>
          <div class="field"><span>単位</span><Combo :bind="Some(props.s.unit)" :options="Opt.of(units)" /></div>
        </template>
      </div>
      <div v-if="showDays(props.s)" class="field"><span>曜日</span>
        <div class="days"><button v-for="d in dayNames" type="button" :class="dayCls(props.s, d._1)" @click="toggleDay(props.s, d._1)">{{ d._2 }}</button></div>
      </div>
      <div v-if="showMonthly(props.s)" class="row">
        <div class="field"><span>毎月のパターン</span><Combo :bind="Some(props.s.monthly)" :options="Opt.of(monthlyOpts)" /></div>
        <label v-if='props.s.monthly.mapC(_ == "day")' class="field"><span>日付（ない月は末日）</span><input type="number" min="1" max="31" class="num" v-model="props.s.dom"></label>
        <template v-if='props.s.monthly.mapC(_ == "weekday")'>
          <div class="field"><span>週</span><Combo :bind="Some(props.s.nth)" :options="Opt.of(nthOpts)" /></div>
          <div class="field"><span>曜日</span><Combo :bind="Some(props.s.wday)" :options="Opt.of(dayNames.map((k, v) => (k.toString, v + &quot;曜日&quot;)))" /></div>
        </template>
      </div>
      <div class="row">
        <label v-if="showTime(props.s)" class="field"><span>実行する時刻</span><input type="time" v-model="props.s.time"></label>
        <div class="field grow"><span>タイムゾーン</span><Combo :bind="Some(props.s.zone)" :options="Opt.names(zones)" /></div>
      </div>
      <div class="row">
        <div class="field"><span>終了日</span><Combo :bind="Some(props.s.endMode)" :options="Opt.of(endOpts)" /></div>
        <label v-if='props.s.endMode.mapC(_ == "date")' class="field"><span>この日まで</span><input type="date" v-model="props.s.endDate"></label>
        <label v-if='props.s.endMode.mapC(_ == "count")' class="field"><span>実行する回数</span><input type="number" min="1" class="num" v-model="props.s.maxRuns"></label>
        <label class="field"><span>開始日時（任意。この日時より前は動かない）</span><input type="datetime-local" v-model="props.s.start"></label>
      </div>
      <p class="small"><b>次回の実行:</b> <span data-testid="sched-next">{{ nextText(props.s) }}</span>
        <a v-if="previewRuns(props.s).mapC(_.size > 1)" href="#" @click.prevent="props.s.showRuns := !props.s.showRuns.v">次の {{ previewRuns(props.s).mapC(_.size.toString) }} 回</a></p>
      <ol v-if="props.s.showRuns" class="small runs" data-testid="sched-runs"><li v-for="t in previewRuns(props.s)">{{ t }}</li></ol>
      <label class="field"><span>対象のタスク（検索条件。一致したタスクごとにアクションを実行。空ならタスクなしで1回）</span><input type="text" v-model="props.s.query" placeholder="is:overdue"></label>
    </div>
    <label v-if='isType(props.s, "incoming_webhook")' class="field"><span>対象のタスク（検索条件。本文に taskKey があればそのタスク。保存後に受信 URL が発行されます）</span><input type="text" v-model="props.s.query"></label>
  </div>
</template>

<style scoped>
.part { display: contents; }
.sched { display: flex; flex-direction: column; gap: .4rem; }
.sched .num { width: 6rem; }
.days { display: flex; gap: 4px; }
.day { min-width: 2.4rem; }
.day.on { background: var(--accent-weak); border-color: var(--accent); color: var(--accent); }
.runs { margin: 0 0 0 1.4rem; }
</style>
