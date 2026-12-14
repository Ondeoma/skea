<script lang="scala">
import skea.web.*
import skea.web.parts.*
import io.circe.Json
import io.circe.syntax.*

// 自動化のルールの流れ（左側）: トリガー・条件・アクションのカードを並べ、アクションを足す・並べ替える・消す
case class Props(s: Automations.State)

/** 流れの表示の 1 行（kind: step・branch（枝の見出し）・add（足すボタン））. path は step なら位置、branch・add なら入れ物 */
case class FlowRow(kind: String, depth: Int, path: String, json: Json, label: String)
private def flowOf(list: List[Json], cont: List[String], depth: Int): List[FlowRow] =
  list.zipWithIndex.flatMap { (j, i) =>
    val p = cont :+ i.toString
    def branch(br: String, label: String) = {
      val c = (p :+ br).mkString("/")
      FlowRow("branch", depth + 1, c, Json.Null, label) :: (flowOf(AutomationStep.branchOf(j, br), p :+ br, depth + 1) :+ FlowRow("add", depth + 1, c, Json.Null, ""))
    }
    FlowRow("step", depth, p.mkString("/"), j, "") :: (j.hcursor.get[String]("type").getOrElse("") match {
      case "if" => branch("then", "IF 当てはまるとき") ++ branch("else", "ELSE それ以外のとき")
      case "for_each" => branch("actions", "繰り返し（対象のタスクごとに）")
      case _ => Nil
    })
  }
def flowRows(s: Automations.State) = computed { flowOf(s.steps.v, Nil, 0) :+ FlowRow("add", 0, "", Json.Null, "") }
def rowStyle(r: FlowRow): String = s"margin-left: ${r.depth * 1.8}rem"
def lineStyle(r: FlowRow): String = s"margin-left: ${r.depth * 1.8 + 1.6}rem"
def cardCls(s: Automations.State, key: String): String = if (s.sel.v == key) "card on" else "card"
def stepCls(s: Automations.State, r: FlowRow): String = cardCls(s, "a:" + r.path) + (if (r.json.hcursor.get[String]("type").contains("if")) " branchy" else "")
def isAdding(s: Automations.State, cont: String) = s.adding.mapC(_.contains(cont))

def startAdd(s: Automations.State, cont: String): Unit = s.adding := (if (s.adding.v.contains(cont)) None else Some(cont))
def addStep(s: Automations.State, t: String): Unit = if (t.nonEmpty) {
  val cont = AutomationStep.contOf(s.adding.v.getOrElse(""))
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
  s.steps := AutomationStep.mapList(s.steps.v, cont, l => { at = l.size; l :+ base })
  s.adding := None
  s.sel := "a:" + (cont :+ at.toString).mkString("/")
}
def moveStep(s: Automations.State, path: String, d: Int): Unit = {
  val p = AutomationStep.contOf(path)
  val i = p.last.toInt
  var moved = false
  s.steps := AutomationStep.mapList(s.steps.v, p.init, l => {
    val j = i + d
    if (j >= 0 && j < l.size) { moved = true; val v = l.toVector; v.updated(i, v(j)).updated(j, v(i)).toList } else l
  })
  if (moved) s.sel := "a:" + (p.init :+ (i + d).toString).mkString("/")
}
def removeStep(s: Automations.State, path: String): Unit = {
  val p = AutomationStep.contOf(path)
  s.steps := AutomationStep.mapList(s.steps.v, p.init, _.patch(p.last.toInt, Nil, 1))
  s.sel := "trigger"
}
</script>

<template>
  <div class="flow" data-testid="flow">
    <div :class='cardCls(props.s, "trigger")' data-testid="card-trigger" @click='props.s.sel := "trigger"'>
      <span class="ico">{{ AutomationTrigger.triggerIcon(props.s) }}</span>
      <div class="grow"><div class="ttl">{{ AutomationTrigger.triggerLabel(props.s.ttype.v) }}</div><div class="sub">{{ AutomationTrigger.triggerSummary(props.s) }}</div></div>
    </div>
    <div class="line"></div>
    <div :class='cardCls(props.s, "cond")' data-testid="card-cond" @click='props.s.sel := "cond"'>
      <span class="ico">🔍</span>
      <div class="grow"><div class="ttl">条件</div><div class="sub">{{ AutomationCondition.condSummary(props.s) }}</div></div>
    </div>
    <div class="line"></div>
    <template v-for="r in flowRows(props.s)" :key='r.kind + ":" + r.path'>
      <template v-if='r.kind == "step"'>
        <div :class="stepCls(props.s, r)" :style="rowStyle(r)" data-testid="card-step" @click='props.s.sel := "a:" + r.path'>
          <span class="ico">{{ AutomationStep.stepIcon(r.json) }}</span>
          <div class="grow"><div class="ttl">{{ AutomationStep.stepTitle(r.json) }}</div><div class="sub">{{ AutomationStep.stepSummary(r.json) }}</div></div>
          <div class="ops">
            <button type="button" class="ghost small" title="上へ" @click.stop="moveStep(props.s, r.path, -1)">↑</button>
            <button type="button" class="ghost small" title="下へ" @click.stop="moveStep(props.s, r.path, 1)">↓</button>
            <button type="button" class="ghost small" title="削除" @click.stop="removeStep(props.s, r.path)">✕</button>
          </div>
        </div>
        <div class="line" :style="lineStyle(r)"></div>
      </template>
      <div v-if='r.kind == "branch"' class="branch" :style="rowStyle(r)"><span class="pill">{{ r.label }}</span></div>
      <template v-if='r.kind == "add"'>
        <div class="addrow" :style="rowStyle(r)">
          <button type="button" class="add" data-testid="add-step" :title='if (r.depth == 0) "アクションを足す" else "この枝にアクションを足す"' @click="startAdd(props.s, r.path)">{{ if (r.depth == 0) "＋ アクションを足す" else "＋" }}</button>
          <div v-if="isAdding(props.s, r.path)" class="picker">
            <Combo :options="AutomationStep.actionTypeOpts" :keep="false" placeholder="アクションを選ぶ…" :onChange="v => addStep(props.s, v)" />
          </div>
        </div>
        <div v-if="r.depth > 0" class="line" :style="lineStyle(r)"></div>
      </template>
    </template>
  </div>
</template>

<style scoped>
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
.add { align-self: flex-start; border-style: dashed; }
.picker { margin-top: .4rem; }
</style>
