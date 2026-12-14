<script lang="scala">
import skea.web.*
import skea.web.parts.*
import io.circe.Json
import io.circe.parser.parse
import io.circe.syntax.*
import skea.shared.*

// 自動化のルールのアクション: 種類ごとの入力欄・カードの要約と、選んだアクション（条件分岐を含む）の編集
// アクションの位置は sel（"a:0"・"a:0/then/1" のような、配列の番号と枝の名前の並び）で表す
case class Props(s: Automations.State)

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
def selPath(s: Automations.State): Option[List[String]] = Option(s.sel.v).filter(_.startsWith("a:")).map(_.drop(2).split("/").toList)
def branchOf(j: Json, br: String): List[Json] = j.hcursor.downField(br).focus.flatMap(_.asArray).map(_.toList).getOrElse(Nil)
private def stepAt(list: List[Json], path: List[String]): Option[Json] = path match {
  case List(i) => i.toIntOption.flatMap(list.lift)
  case i :: br :: rest => i.toIntOption.flatMap(list.lift).flatMap(j => stepAt(branchOf(j, br), rest))
  case _ => None
}
/** 入れ物（cont: Nil は一番上、"0" :: "then" :: … は枝の中）の配列を f で変える */
def mapList(list: List[Json], cont: List[String], f: List[Json] => List[Json]): List[Json] = cont match {
  case i :: br :: rest =>
    list.zipWithIndex.map((j, n) => if (i.toIntOption.contains(n)) j.mapObject(_.add(br, Json.fromValues(mapList(branchOf(j, br), rest, f)))) else j)
  case _ => f(list)
}
def contOf(path: String): List[String] = if (path.isEmpty) Nil else path.split("/").toList
def selStep(s: Automations.State): Option[Json] = selPath(s).flatMap(stepAt(s.steps.v, _))
def isIfSel(s: Automations.State) = computed { selStep(s).exists(_.hcursor.get[String]("type").contains("if")) }
def fieldsOf(s: Automations.State) = computed { selStep(s).flatMap(j => specOf(j.hcursor.get[String]("type").getOrElse(""))).map(_._4).getOrElse(Nil) }
def selTitle(s: Automations.State) = computed { selStep(s).map(stepTitle).getOrElse("") }

def stepStr(s: Automations.State, k: String): String =
  selStep(s).flatMap(_.hcursor.downField(k).focus).filterNot(_.isNull).map(j => j.asString.getOrElse(j.noSpaces)).getOrElse("")
def stepJsonText(s: Automations.State, k: String): String =
  selStep(s).flatMap(_.hcursor.downField(k).focus).filterNot(_.isNull).map(j => j.asString.getOrElse(j.spaces2)).getOrElse("")
/** 選択肢の欄に出す値（種類・優先度は「タスク」「高」のような書き方も選択肢の値に合わせる） */
def stepShows(s: Automations.State, f: Field) = computed {
  val v = stepStr(s, f.key)
  f.kind match {
    case "tasktype" => TaskType.parse(v).getOrElse(v)
    case "priority" => Priority.parse(v).getOrElse(v)
    case _ => v
  }
}

private def updateSel(s: Automations.State)(f: io.circe.JsonObject => io.circe.JsonObject): Unit =
  selPath(s).foreach(p => s.steps := mapList(s.steps.v, p.init, _.zipWithIndex.map((j, n) => if (p.last.toIntOption.contains(n)) j.mapObject(f) else j)))
def setStep(s: Automations.State, k: String, v: String): Unit = updateSel(s)(o => if (v.isEmpty) o.remove(k) else o.add(k, v.asJson))
def appendStep(s: Automations.State, k: String, v: String): Unit = if (v.nonEmpty) setStep(s, k, stepStr(s, k) + v)
/** JSON の欄（読めなければ、本文だけは文字として残す） */
def setStepJson(s: Automations.State, k: String, v: String): Unit =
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
    case "if" => List(c.downField("condition").focus.flatMap(AutomationCondition.condRowsOf).fold("（JSON の条件）")((m, rs) => if (rs.isEmpty) "（条件なし）" else AutomationCondition.condText(m, rs)))
    case "log" => g("message").toList
    case _ => Nil
  }
  parts.mkString(" ・ ").take(120)
}

// ---- 分岐（If）の条件の欄（選んでいる分岐のアクションの condition を直す）
private def ifCond(s: Automations.State) = selStep(s).flatMap(_.hcursor.downField("condition").focus).flatMap(AutomationCondition.condRowsOf)
def ifComplex(s: Automations.State) = computed { selStep(s).exists(j => j.hcursor.downField("condition").focus.exists(AutomationCondition.condRowsOf(_).isEmpty)) }
def ifMode(s: Automations.State) = computed { ifCond(s).map(_._1).getOrElse("all") }
def ifRows(s: Automations.State) = computed { ifCond(s).map(_._2.zipWithIndex).getOrElse(Nil) }
private def setIf(s: Automations.State, f: (String, List[(String, String, String)]) => (String, List[(String, String, String)])): Unit = {
  val (m, rs) = f.tupled(ifCond(s).getOrElse(("all", Nil)))
  updateSel(s)(_.add("condition", AutomationCondition.rowsCond(m, rs)))
}
def setIfMode(s: Automations.State, m: String): Unit = setIf(s, (_, rs) => (m, rs))
def addIfRow(s: Automations.State): Unit = setIf(s, (m, rs) => (m, rs :+ (("task.status.name", "eq", ""))))
def removeIfRow(s: Automations.State, i: Int): Unit = setIf(s, (m, rs) => (m, rs.patch(i, Nil, 1)))
def setIfRow(s: Automations.State, i: Int, f: ((String, String, String)) => (String, String, String)): Unit =
  setIf(s, (m, rs) => (m, rs.zipWithIndex.map((r, n) => if (n == i) f(r) else r)))
def ifRowShows(s: Automations.State, i: Int, which: Int) = computed { ifCond(s).flatMap(_._2.lift(i)).map(r => if (which == 0) r._1 else r._2).getOrElse("") }
def ifModeCls(s: Automations.State, m: String) = computed { if (ifMode(s).v == m) "chip on" else "chip" }
</script>

<template>
  <div class="part">
    <template v-if="isIfSel(props.s)">
      <p class="muted small">条件に当てはまれば「IF」の枝のアクションを、当てはまらなければ「ELSE」の枝のアクションを実行します。枝の中の「＋」でアクションを足します。</p>
      <template v-if="ifComplex(props.s).mapC(!_)">
        <span class="small">次の場合に IF の枝を実行…</span>
        <div class="row">
          <button type="button" :class='ifModeCls(props.s, "all")' data-testid="if-all" @click='setIfMode(props.s, "all")'>すべての条件が一致する</button>
          <button type="button" :class='ifModeCls(props.s, "any")' data-testid="if-any" @click='setIfMode(props.s, "any")'>少なくとも 1 つの条件が一致する</button>
        </div>
        <div v-for="x in ifRows(props.s)" :key="x._2" class="cond-row" data-testid="if-row">
          <Combo :live="Some(AutomationCondition.condFieldOpts)" :shows="Some(ifRowShows(props.s, x._2, 0))" :small="true" placeholder="項目" :onChange="v => setIfRow(props.s, x._2, y => (v, y._2, y._3))" />
          <Combo :options="Opt.of(AutomationCondition.condOps)" :shows="Some(ifRowShows(props.s, x._2, 1))" :small="true" :onChange="v => setIfRow(props.s, x._2, y => (y._1, v, y._3))" />
          <input v-if="AutomationCondition.noValue(x._1._2) == false" type="text" class="small grow" :value="x._1._3" placeholder="値（差し込みの値も可）" @change="setIfRow(props.s, x._2, y => (y._1, y._2, Dom.value(event)))">
          <button type="button" class="ghost small" title="削除" @click="removeIfRow(props.s, x._2)">✕</button>
        </div>
        <button type="button" class="small" data-testid="add-if-row" @click="addIfRow(props.s)">＋ 条件を足す</button>
      </template>
      <label v-if="ifComplex(props.s)" class="field"><span>条件（JSON）</span>
        <textarea class="code small-code" :value='stepJsonText(props.s, "condition")' @change='setStepJson(props.s, "condition", Dom.value(event))'></textarea></label>
    </template>
    <div v-for="f in fieldsOf(props.s)" :key="f.key" class="field">
      <span>{{ f.label }}</span>
      <div v-if='f.kind == "text"' class="textrow">
        <input type="text" class="grow" :value="stepStr(props.s, f.key)" :placeholder="f.hint" :data-testid='"f-" + f.key' @change="setStep(props.s, f.key, Dom.value(event))">
        <Combo :options="smartOpts" :keep="false" :small="true" placeholder="{ }" :onChange="v => appendStep(props.s, f.key, v)" />
      </div>
      <template v-if='f.kind == "textarea"'>
        <textarea class="desc" :value="stepStr(props.s, f.key)" :data-testid='"f-" + f.key' @change="setStep(props.s, f.key, Dom.value(event))"></textarea>
        <div class="row"><Combo :options="smartOpts" :keep="false" :small="true" placeholder="{ } 値を差し込む" :onChange="v => appendStep(props.s, f.key, v)" /></div>
      </template>
      <textarea v-if='f.kind == "json"' class="code small-code" :value="stepJsonText(props.s, f.key)" @change="setStepJson(props.s, f.key, Dom.value(event))"></textarea>
      <Combo v-if='Set("text", "textarea", "json")(f.kind) == false' :live="Some(optsFor(f.kind))" :shows="Some(stepShows(props.s, f))"
        :clearLabel="clearLabelFor(f.kind)" :onChange="v => setStep(props.s, f.key, v)" />
      <small v-if='f.hint.nonEmpty && f.kind != "text"' class="muted">{{ f.hint }}</small>
    </div>
  </div>
</template>

<style scoped>
.part { display: contents; }
.small-code { min-height: 4rem; }
.chip { border-radius: 8px; }
.chip.on { background: var(--accent-weak); border-color: var(--accent); color: var(--accent); }
.cond-row { display: flex; gap: .3rem; align-items: center; flex-wrap: wrap; }
.desc { min-height: 9rem; }
.textrow { display: flex; gap: .3rem; align-items: center; }
.textrow input { flex: 1; min-width: 0; }
.textrow > :last-child { flex: none; width: 4.5rem; }
</style>
