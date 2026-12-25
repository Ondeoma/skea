<script lang="scala">
import skea.web.*
import skea.web.parts.*
import io.circe.Json
import io.circe.parser.parse
import io.circe.syntax.*
import skea.shared.*

import java.util.UUID
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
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
  watch(AutomationTrigger.scheduleText(s), false)((_, _) => AutomationTrigger.refreshPreview(s))
  watch(s.ttype, false)((_, _) => AutomationTrigger.refreshPreview(s))
}


private def csv(s: String): Json = s.split(',').map(_.trim).filter(_.nonEmpty).toList.asJson
private def pretty(j: Json): String = j.spaces2

def edit(s: State, r: Option[RuleDto]): Unit = {
  val t = r.map(_.trigger).getOrElse(Json.obj("type" -> "task_created".asJson)).hcursor
  def str(k: String) = t.get[List[String]](k).map(_.mkString(", ")).orElse(t.get[String](k)).getOrElse("")
  s.name := r.map(_.name).getOrElse("")
  s.enabled := r.forall(_.enabled)
  s.ttype := t.get[String]("type").getOrElse("task_created")
  s.from := str("from"); s.to := str("to"); s.fields := str("fields")
  AutomationTrigger.loadSchedule(s, t)
  s.query := t.get[String]("query").getOrElse("")
  s.condition := t.downField("condition").focus.filterNot(_.isNull).map(pretty).getOrElse("")
  s.actions := r.map(x => pretty(x.actions)).getOrElse("[\n  {\"type\": \"comment\", \"text\": \"自動化: {{task.key}}\"}\n]")
  s.runAs := r.flatMap(_.runAs).map(_.id.toString).getOrElse("")
  s.error := ""
  s.jsonMode := false; s.sel := "trigger"; s.adding := None
  fromText(s)
  s.editing := Some(r)
  AutomationTrigger.refreshPreview(s)
}

def trigger(s: State): Either[String, Json] = {
  val base = s.ttype.v match {
    case "status_changed"   => Json.obj("from" -> csv(s.from.v), "to" -> csv(s.to.v))
    case "task_updated"     => Json.obj("fields" -> csv(s.fields.v))
    case "scheduled"        => Json.obj("schedule" -> AutomationTrigger.schedule(s), "query" -> Option(s.query.v).filter(_.nonEmpty).asJson)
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

/** カードの内容を JSON の文字にする（保存・JSON で編集のとき） */
def toText(s: State): Unit = {
  s.actions := Json.fromValues(s.steps.v).spaces2
  if (!s.condComplex.v) {
    val rows = s.condRows.v.filter(_._1.nonEmpty)
    s.condition := (rows match {
      case Nil => ""
      case List(r) => AutomationCondition.rowJson(r).spaces2
      case rs => Json.obj(s.condMode.v -> Json.fromValues(rs.map(AutomationCondition.rowJson))).spaces2
    })
  }
}

/** JSON の文字をカードにする（読めなければ JSON のまま） */
def fromText(s: State): Boolean = {
  val acts = parse(s.actions.v).toOption.flatMap(_.asArray).map(_.toList)
  acts.foreach(s.steps := _)
  val cond = if (s.condition.v.trim.isEmpty) Some(Json.Null) else parse(s.condition.v).toOption
  cond.map(AutomationCondition.condRowsOf) match {
    case Some(Some((m, rs))) => s.condMode := m; s.condRows := rs; s.condComplex := false
    case _ => s.condComplex := true
  }
  acts.isDefined && cond.isDefined
}

def toggleJson(s: State): Unit =
  if (!s.jsonMode.v) { toText(s); s.jsonMode := true }
  else if (fromText(s)) { s.error := ""; s.jsonMode := false; s.sel := "trigger" }
  else s.error := "JSON が正しくないため、カードの表示に戻せません"

/** 一覧の「次回の実行」 */
def ruleNext(r: RuleDto): String = r.nextRunAt.map(Fmt.dateTime).getOrElse("")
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
            <td class="small">{{ AutomationTrigger.triggerLabel(r.trigger.hcursor.get[String]("type").getOrElse("")) }}</td>
            <td><input type="checkbox" :checked="r.enabled" :disabled="Store.isProjectAdmin.mapC(!_)" @change="toggle(s, r)"></td>
            <td class="small muted" :title='r.lastRunAt.map(Fmt.dateTime).getOrElse("")'>{{ r.lastRunAt.map(Fmt.ago).getOrElse("") }}</td>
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
            <AutomationFlow :s="s" />

            <div class="side panel">
              <template v-if='s.sel.mapC(_ == "trigger")'>
                <h3>トリガー（いつ動かすか）</h3>
                <AutomationTrigger :s="s" label="きっかけ" />
              </template>
              <template v-if='s.sel.mapC(_ == "cond")'>
                <h3>条件（当てはまるときだけ動かす）</h3>
                <AutomationCondition :s="s" />
              </template>
              <template v-if='s.sel.mapC(_.startsWith("a:"))'>
                <h3>{{ AutomationStep.selTitle(s) }}</h3>
                <AutomationStep :s="s" />
              </template>
              <p class="small"><a href="#" @click.prevent="s.help := !s.help.v">差し込みの値・書き方の説明</a></p>
              <AutomationHelp v-if="s.help" />
            </div>
          </div>

          <template v-if="s.jsonMode">
            <AutomationTrigger :s="s" label="トリガー" />
            <label class="field"><span>条件（JSON、任意） <a href="#" @click.prevent="s.help := !s.help.v">書き方</a></span><textarea class="code small-code" v-model="s.condition"></textarea></label>
            <AutomationHelp v-if="s.help" />
            <label class="field"><span>アクション（JSON の配列）</span><textarea class="code" v-model="s.actions"></textarea></label>
          </template>

          <div class="field"><span>実行するユーザー</span>
            <Combo :bind="Some(s.runAs)" :live="Some(members.mapC(Opts.users))" clearLabel="最後に保存した人" /></div>
          <p v-if="s.error.mapC(_.nonEmpty)" class="error">{{ s.error }}</p>
          <div class="actions save-actions"><button type="button" @click="s.editing := None">キャンセル</button><button type="submit" class="primary">保存</button></div>
        </form>
    </Modal>
  </section>
</template>

<style scoped>
.small-code { min-height: 4rem; }
.builder { display: grid; grid-template-columns: minmax(260px, 1fr) minmax(320px, 1.3fr); gap: 1rem; align-items: start; }
@media (max-width: 860px) { .builder { grid-template-columns: minmax(0, 1fr); } }
.side { display: flex; flex-direction: column; gap: .5rem; position: sticky; top: 0; }
.side h3 { margin: 0; }
</style>
