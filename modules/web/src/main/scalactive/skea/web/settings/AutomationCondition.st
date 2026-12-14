<script lang="scala">
import skea.web.*
import skea.web.parts.*
import io.circe.Json
import io.circe.syntax.*

// 自動化のルールの条件（当てはまるときだけ動かす）の編集. 条件の JSON と行（項目・比較・値）の読み書きもここに置く
case class Props(s: Automations.State)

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
def condIndexed(s: Automations.State) = computed { s.condRows.v.zipWithIndex }
def setRow(s: Automations.State, i: Int, f: ((String, String, String)) => (String, String, String)): Unit =
  s.condRows := s.condRows.v.zipWithIndex.map((r, n) => if (n == i) f(r) else r)
def rowShows(s: Automations.State, i: Int, which: Int) = computed { s.condRows.v.lift(i).map(r => if (which == 0) r._1 else r._2).getOrElse("") }
/** 条件の行を文にする（「ステータス が「完了」と等しい かつ …」） */
def condText(mode: String, rows: List[(String, String, String)]): String =
  rows.map((f, o, v) => condFields.find(_._1 == f).map(_._2).getOrElse(f.stripPrefix("task.fields.")) + " " +
    condOps.find(_._1 == o).map(_._2).getOrElse(o).replace("次", if (noValue(o)) "" else s"「$v」")).mkString(if (mode == "any") " または " else " かつ ")
def condSummary(s: Automations.State) = computed {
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

def rowJson(r: (String, String, String)): Json =
  Json.obj("field" -> r._1.asJson, "op" -> r._2.asJson).deepMerge(if (noValue(r._2)) Json.obj() else Json.obj("value" -> r._3.asJson))
</script>

<template>
  <div class="part">
    <template v-if="props.s.condComplex.mapC(!_)">
      <div class="row small">
        <label><input type="radio" name="condmode" :checked='props.s.condMode.mapC(_ == "all")' @change='props.s.condMode := "all"'> すべて満たす</label>
        <label><input type="radio" name="condmode" :checked='props.s.condMode.mapC(_ == "any")' @change='props.s.condMode := "any"'> どれかを満たす</label>
      </div>
      <div v-for="r in condIndexed(props.s)" :key="r._2" class="cond-row" data-testid="cond-row">
        <Combo :live="Some(condFieldOpts)" :shows="Some(rowShows(props.s, r._2, 0))" :small="true" placeholder="項目" :onChange="v => setRow(props.s, r._2, x => (v, x._2, x._3))" />
        <Combo :options="Opt.of(condOps)" :shows="Some(rowShows(props.s, r._2, 1))" :small="true" :onChange="v => setRow(props.s, r._2, x => (x._1, v, x._3))" />
        <input v-if="noValue(r._1._2) == false" type="text" class="small grow" :value="r._1._3" placeholder="値（差し込みの値も可）" @change="setRow(props.s, r._2, x => (x._1, x._2, Dom.value(event)))">
        <button type="button" class="ghost small" title="削除" @click="props.s.condRows := props.s.condRows.v.patch(r._2, Nil, 1)">✕</button>
      </div>
      <button type="button" class="small" data-testid="add-cond" @click='props.s.condRows := props.s.condRows.v :+ (("task.status.name", "eq", ""))'>＋ 条件を足す</button>
      <p class="muted small">条件がなければ、いつも動きます。入れ子の条件は「JSON で編集」で書けます。</p>
    </template>
    <template v-if="props.s.condComplex">
      <label class="field"><span>条件（JSON）</span><textarea class="code small-code" v-model="props.s.condition"></textarea></label>
      <button type="button" class="small" @click='props.s.condition := ""; props.s.condRows := Nil; props.s.condComplex := false'>条件を消してカードで作り直す</button>
    </template>
  </div>
</template>

<style scoped>
.part { display: contents; }
.small-code { min-height: 4rem; }
.cond-row { display: flex; gap: .3rem; align-items: center; flex-wrap: wrap; }
</style>
