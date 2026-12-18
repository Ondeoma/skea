<script lang="scala">
import skea.web.*
import skea.shared.*
import skea.web.parts.*
import org.scalajs.dom

import java.util.UUID
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

// プロジェクトをまたぐボード（/board）: 参加しているすべてのプロジェクトのタスクを、ステータスの区分の列に並べる.
// 人で絞って、列の中でカードを入れ替えると優先順位になる（並びは全員で共有）. 列をまたぐとステータスも変わる.
// "ユーザ"として参加している窓口は、自分に見える問い合わせだけを出す（動かせない. 押すと窓口の画面で開く）.
case class State(board: RV[Option[CrossBoardDto]] = RV(None),
                 q: RV[String] = RV(""),
                 who: RV[String] = RV(Prefs.get("xboard.who", "me")),
                 project: RV[String] = RV(Prefs.get("xboard.project", "")),
                 opened: RV[Option[String]] = RV(None))

def initState() = State()

def load(s: State): Unit = Api.crossBoard().foreach(b => s.board := Some(b))

def mounted(s: State): Unit = {
  pageTitle("全体ボード")
  load(s)
  watch(Store.tick, false)((_, _) => if (Dnd.drag.v.isEmpty) load(s))
}

def cards(s: State): List[CrossCardDto] = s.board.v.toList.flatMap(_.cards)

private def visible(s: State, c: CrossCardDto): Boolean = {
  val t = c.task
  Fmt.taskMatches(t, s.q.v) &&
  (s.project.v.isEmpty || c.projectKey == s.project.v) &&
  (s.who.v match {
    case ""     => true
    case "none" => t.assignee.isEmpty
    case "me"   => t.assignee.exists(a => Store.myId.contains(a.id))
    case id     => t.assignee.exists(_.id.toString == id)
  })
}

def setWho(s: State, v: String): Unit = { s.who := v; Prefs.set("xboard.who", v) }
def setProject(s: State, v: String): Unit = { s.project := v; Prefs.set("xboard.project", v) }
def whoClass(s: State, w: String) = s.who.mapC(x => if (x == w) "chip active" else "chip")

/** 絞り込みに出す人（カードの担当者. 名前の順）. */
def people(s: State) = s.board.mapC(_.toList.flatMap(_.cards).flatMap(_.task.assignee).distinctBy(_.id).sortBy(_.name)
  .map(u => Opt(u.id.toString, u.name)))
/** 選択欄に出す人（全員・自分・未割り当てのときは空）. */
def personValue(s: State): String = s.who.v match {
  case "" | "me" | "none" => ""
  case id                 => id
}
def projectOpts(s: State) = s.board.mapC(_.toList.flatMap(_.cards).map(c => c.projectKey -> c.projectName).distinct.sortBy(_._1)
  .map((k, n) => Opt(k, s"$k $n")))

/** 列（ステータスの区分）. */
val columns: List[String] = StatusCategory.all
def colTitle(c: String): String = StatusCategory.label(c)

def column(s: State, cat: String) = computed { cards(s).filter(c => c.category == cat && visible(s, c)) }
def rows(s: State, cat: String) = computed { Dnd.rows(cat, column(s, cat).v.map(_.task)) }
def count(s: State, cat: String) = column(s, cat).mapC(_.size.toString)
def card(s: State, r: DndRow): Option[CrossCardDto] = r.task.flatMap(t => cards(s).find(_.task.id == t.id))

def doneNote(s: State) = s.board.mapC(_.fold("")(b => s"完了は、完了して ${b.doneDays} 日以内のもの"))
def truncated(s: State) = s.board.mapC(_.exists(_.truncated))
def isEmpty(s: State) = computed { s.board.v.isDefined && cards(s).forall(c => !visible(s, c)) }

// ---------------------------------------------------------------- ドラッグ＆ドロップ

def startDrag(s: State, r: DndRow, cat: String, e: dom.Event): Unit =
  card(s, r).filter(_.editable).foreach(c => Dnd.start(c.task, cat, column(s, cat).v.map(_.task), e))

/** 落としたとき: 画面をすぐに変え、列の並び（絞り込みで出ているもの）を送る. */
def drop(s: State, cat: String, e: dom.Event): Unit = {
  val col = column(s, cat).v.map(_.task)
  Dnd.drop(cat, col, e).foreach { (id, after, before) =>
    cards(s).find(_.task.id == id).foreach { moved =>
      val order = reinsert(col.filterNot(_.id == id).map(_.id), id, after, before)(identity)
      Flip.animate(s.board.v.foreach(b => s.board := Some(b.copy(cards =
        reinsert(b.cards.filterNot(_.task.id == id), moved.copy(category = cat), after, before)(_.task.id)))))
      val category = Option.when(moved.category != cat)(cat)
      Api.crossMove(CrossMoveReq(id, category, order)).onComplete {
        case scala.util.Success(_)   => if (category.isDefined) { Store.changed(); load(s) }
        case scala.util.Failure(err) => Toasts.error(err); load(s)
      }
    }
  }
}

/** 一覧の before の前（無ければ after の後ろ, どちらも無ければ末尾）に入れる. */
private def reinsert[A](rest: List[A], x: A, after: Option[UUID], before: Option[UUID])(id: A => UUID): List[A] = {
  val i = before.map(b => rest.indexWhere(id(_) == b)).filter(_ >= 0)
    .getOrElse(after.map(a => rest.indexWhere(id(_) == a) + 1).getOrElse(rest.size))
  rest.take(i) ++ List(x) ++ rest.drop(i)
}

def dragAttr(s: State, r: DndRow): String = if (card(s, r).exists(_.editable)) "true" else "false"

/** カードのクリック: エージェントは詳細をモーダルで、"ユーザ"は窓口の画面で開く（ドラッグの直後は無視）. */
def open(s: State, r: DndRow): Unit = if (!Dnd.recentlyDropped) card(s, r).foreach { c =>
  if (c.agent) s.opened := Some(c.task.key) else Router.go("/help/t/" + c.task.key)
}

def closeTask(s: State): Unit = { s.opened := None; load(s) }
def colClass(cat: String) = Dnd.zoneClass(cat, "col")
</script>

<template>
  <div class="page wide xboard">
    <div class="row head">
      <h1>全体ボード</h1>
      <span class="muted small">参加しているすべてのプロジェクトのタスク。列の中の並びは優先順位として全員で共有されます。</span>
    </div>
    <div class="filters">
      <input type="search" v-model="s.q" placeholder="絞り込み" class="fq">
      <div class="avatars">
        <button :class='whoClass(s, "")' @click='setWho(s, "")'>全員</button>
        <button :class='whoClass(s, "me")' @click='setWho(s, "me")' title="自分が担当のタスクだけ">👤 自分</button>
        <button :class='whoClass(s, "none")' @click='setWho(s, "none")'>未割り当て</button>
      </div>
      <Combo :live="Some(people(s))" :value="personValue(s)" clearLabel="担当者を選ぶ…" :small="true" :onChange='v => setWho(s, if (v.isEmpty) "me" else v)' />
      <Combo :live="Some(projectOpts(s))" :value="s.project.v" clearLabel="すべてのプロジェクト" :small="true" :onChange="v => setProject(s, v)" />
      <span class="grow"></span>
      <span class="muted small">{{ doneNote(s) }}</span>
    </div>
    <p v-if="truncated(s)" class="muted small">カードが多いため、一部だけを出しています。プロジェクトで絞ってください。</p>
    <p v-if="isEmpty(s)" class="muted">条件に合うタスクはありません</p>
    <div class="board">
      <div class="cols">
        <section v-for="cat in columns" :key="cat" :class="colClass(cat)" @dragover="Dnd.over(cat, event)" @drop="drop(s, cat, event)">
          <header class="col-head">{{ colTitle(cat) }} <span class="muted">{{ count(s, cat) }}</span></header>
          <div class="cards">
            <div v-for="r in rows(s, cat)" :key="r.key" :class="Dnd.cls(r)" :data-task="r.id" :style="Dnd.gapStyle(r)"
              :draggable="dragAttr(s, r)" @dragstart="startDrag(s, r, cat, event)" @dragend="Dnd.end()" @click="open(s, r)">
              <template v-for="c in card(s, r).toList" :key="c.task.id">
                <div class="pline small"><span class="pkey">{{ c.projectKey }}</span><span class="muted">{{ c.statusName }}</span><span v-if="!c.agent" class="muted">· 問い合わせ</span></div>
                <TaskCard :task="c.task" :meta="None" />
              </template>
            </div>
          </div>
        </section>
      </div>
    </div>
    <Modal v-for="k in s.opened.mapC(_.toList)" :key="k" :xwide="true" :onClose="_ => closeTask(s)">
      <TaskView :taskKey="k" :modal="true" :onClose="_ => closeTask(s)" />
    </Modal>
  </div>
</template>

<style scoped>
.xboard { padding-bottom: 1rem; }
.head { align-items: baseline; gap: .8rem; flex-wrap: wrap; }
.filters { display: flex; gap: .6rem; align-items: center; flex-wrap: wrap; margin-bottom: .8rem; }
.fq { width: 200px; }
.avatars { display: flex; gap: .25rem; align-items: center; flex-wrap: wrap; }
.board { overflow-x: auto; padding-bottom: .5rem; }
.cols { display: grid; grid-auto-flow: column; grid-auto-columns: minmax(260px, 1fr); gap: .8rem; align-items: stretch; }
.cols > * { min-width: 0; }
.col { background: var(--col); border-radius: 10px; padding: .5rem; min-height: 65vh; border: 2px solid transparent; }
.col.over { border-color: var(--accent); }
.col-head { font-weight: 600; font-size: .85rem; padding: .1rem .3rem .5rem; }
.cards { display: flex; flex-direction: column; gap: .45rem; }
.pline { display: flex; gap: .4rem; align-items: center; margin: 0 0 .15rem .15rem; }
.pkey { font-weight: 600; font-size: .7rem; padding: 0 .35rem; border-radius: 4px; background: var(--line); }
@media (max-width: 720px) { .cols { grid-auto-columns: 82vw; } .fq { width: 100%; } }
</style>
