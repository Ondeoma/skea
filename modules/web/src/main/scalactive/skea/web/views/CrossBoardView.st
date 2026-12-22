<script lang="scala">
import skea.web.*
import skea.shared.*
import skea.web.parts.*
import org.scalajs.dom

import java.util.UUID
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

// プロジェクトをまたぐボード（/board）: 参加しているすべてのプロジェクトのタスクを、ステータスの列に並べる.
// 列は各プロジェクトのステータスを名前でまとめたもの（同じ名前は同じ列. 並びはできるだけ各プロジェクトのまま）.
// 列の並びと表示は「列の設定」で変えられる（この端末に覚える）. プロジェクトは複数選んで絞れる.
// 人で絞って、列の中でカードを入れ替えると優先順位になる（並びは全員で共有）. 列をまたぐと、同じ名前のステータスに変わる.
// "ユーザ"として参加している窓口は、自分に見える問い合わせだけを出す（動かせない. 押すと窓口の画面で開く）.
case class State(board: RV[Option[CrossBoardDto]] = RV(None),
                 q: RV[String] = RV(""),
                 who: RV[String] = RV(Prefs.get("xboard.who", "me")),
                 // 絞り込むプロジェクトのキー（空ならすべて. 前の 1 つだけの設定も読む）
                 projects: RV[List[String]] = RV(prefList("xboard.projects", Prefs.get("xboard.project", ""))),
                 // 列の並び（列のキー. 無い列は既定の位置に入る）と、隠す列
                 order: RV[List[String]] = RV(prefList("xboard.cols")),
                 hidden: RV[List[String]] = RV(prefList("xboard.hidden")),
                 colsOpen: RV[Boolean] = RV(false),
                 opened: RV[Option[String]] = RV(None))

private def prefList(name: String, fallback: String = ""): List[String] =
  Prefs.get(name, fallback).split("\n").toList.filter(_.nonEmpty)
private def savePref(name: String, l: List[String]): Unit = Prefs.set(name, l.mkString("\n"))

/**
 * 絞り込み（文字・担当者・プロジェクト）は URL のクエリ（q・who・p）に持ち、リロードで同じ状態に戻す.
 * URL に無いものは、この端末に覚えた値（担当者・プロジェクト）を使う.
 */
def initState() = State(
  q = RV(UrlState.getOr("q", "")),
  who = RV(UrlState.getOr("who", Prefs.get("xboard.who", "me"))),
  projects = RV(UrlState.get("p").fold(prefList("xboard.projects", Prefs.get("xboard.project", "")))(_.split(",").toList.filter(_.nonEmpty)))
)

/** 担当者の「全員」は空なので、空でも書く（書かないと、覚えた値に戻るため）. */
private def syncUrl(q: String, who: String, ps: List[String]): Unit =
  UrlState.set(List("q" -> q, "who" -> who, "p" -> ps.mkString(",")), keepEmpty = Set("who"))

def load(s: State): Unit = Api.crossBoard().foreach(b => s.board := Some(b))

def mounted(s: State): Unit = {
  pageTitle("全体ボード")
  load(s)
  syncUrl(s.q.v, s.who.v, s.projects.v)
  watch(computed { (s.q.v, s.who.v, s.projects.v) }, false)((_, v) => syncUrl(v._1, v._2, v._3))
  watch(Store.tick, false)((_, _) => if (Dnd.drag.v.isEmpty) load(s))
}

def cards(s: State): List[CrossCardDto] = s.board.v.toList.flatMap(_.cards)

private def visible(s: State, c: CrossCardDto): Boolean = {
  val t = c.task
  Fmt.taskMatches(t, s.q.v) &&
  (s.projects.v.isEmpty || s.projects.v.contains(c.projectKey)) &&
  (s.who.v match {
    case ""     => true
    case "none" => t.assignee.isEmpty
    case "me"   => t.assignee.exists(a => Store.myId.contains(a.id))
    case id     => t.assignee.exists(_.id.toString == id)
  })
}

def setWho(s: State, v: String): Unit = { s.who := v; Prefs.set("xboard.who", v) }
def addProject(s: State, k: String): Unit = if (k.nonEmpty && !s.projects.v.contains(k)) {
  s.projects := s.projects.v :+ k; savePref("xboard.projects", s.projects.v)
}
def removeProject(s: State, k: String): Unit = { s.projects := s.projects.v.filterNot(_ == k); savePref("xboard.projects", s.projects.v) }
def clearProjects(s: State): Unit = { s.projects := Nil; savePref("xboard.projects", Nil) }
def whoClass(s: State, w: String) = s.who.mapC(x => if (x == w) "chip active" else "chip")

/** 絞り込みに出す人（カードの担当者. 名前の順）. */
def people(s: State) = s.board.mapC(_.toList.flatMap(_.cards).flatMap(_.task.assignee).distinctBy(_.id).sortBy(_.name)
  .map(u => Opt(u.id.toString, u.name)))
/** 選択欄に出す人（全員・自分・未割り当てのときは空）. */
def personValue(s: State): String = s.who.v match {
  case "" | "me" | "none" => ""
  case id                 => id
}
def allProjects(s: State): List[CrossProjectDto] = s.board.v.toList.flatMap(_.projects)
/** 追加できるプロジェクト（選んでいないもの）. */
def projectOpts(s: State) = computed {
  allProjects(s).filterNot(p => s.projects.v.contains(p.key)).map(p => Opt(p.key, s"${p.key} ${p.name}"))
}
def projectName(s: State, k: String): String = allProjects(s).find(_.key == k).fold(k)(p => s"${p.key} ${p.name}")

// ---------------------------------------------------------------- 列（プロジェクトのステータスを名前でまとめる）

/** 絞り込んだプロジェクト（空ならすべて）のステータスからの、既定の列. */
def baseColumns(s: State) = computed {
  CrossBoard.columns(allProjects(s).filter(p => s.projects.v.isEmpty || s.projects.v.contains(p.key)).map(_.statuses))
}
/** 並びを変えたあとの列（保存した並びを先に、無い列は既定の位置に. 隠した列も含む）. */
def orderedColumns(s: State) = computed {
  val base = baseColumns(s).v
  val saved = s.order.v.flatMap(k => base.find(_.key == k)).map(c => CrossStatusDto(c.name, c.category, c.color))
  CrossBoard.columns(List(saved, base.map(c => CrossStatusDto(c.name, c.category, c.color))))
}
def columns(s: State) = computed { orderedColumns(s).v.filterNot(c => s.hidden.v.contains(c.key)) }

def moveColumn(s: State, i: Int, d: Int): Unit = {
  val l = orderedColumns(s).v.map(_.key)
  if (i + d >= 0 && i + d < l.size) {
    s.order := l.updated(i, l(i + d)).updated(i + d, l(i)); savePref("xboard.cols", s.order.v)
  }
}
def toggleColumn(s: State, k: String, show: Boolean): Unit = {
  s.hidden := (if (show) s.hidden.v.filterNot(_ == k) else (s.hidden.v :+ k).distinct); savePref("xboard.hidden", s.hidden.v)
}
def isShown(s: State, k: String) = s.hidden.mapC(!_.contains(k))
def resetColumns(s: State): Unit = { s.order := Nil; s.hidden := Nil; savePref("xboard.cols", Nil); savePref("xboard.hidden", Nil) }
def hiddenNote(s: State) = computed {
  val n = orderedColumns(s).v.count(c => s.hidden.v.contains(c.key)); if (n > 0) s"（$n 列を隠しています）" else ""
}

def column(s: State, key: String) = computed { cards(s).filter(c => CrossBoard.key(c.statusName) == key && visible(s, c)) }
def rows(s: State, cat: String) = computed { Dnd.rows(cat, column(s, cat).v.map(_.task)) }
def count(s: State, cat: String) = column(s, cat).mapC(_.size.toString)
def card(s: State, r: DndRow): Option[CrossCardDto] = r.task.flatMap(t => cards(s).find(_.task.id == t.id))

def doneNote(s: State) = s.board.mapC(_.fold("")(b => s"完了は、完了して ${b.doneDays} 日以内のもの"))
def truncated(s: State) = s.board.mapC(_.exists(_.truncated))
def isEmpty(s: State) = computed { s.board.v.isDefined && cards(s).forall(c => !visible(s, c)) }
def colStyle(c: CrossColumn): String = s"border-top: 3px solid ${c.color}"

// ---------------------------------------------------------------- ドラッグ＆ドロップ

def startDrag(s: State, r: DndRow, cat: String, e: dom.Event): Unit =
  card(s, r).filter(_.editable).foreach(c => Dnd.start(c.task, cat, column(s, cat).v.map(_.task), e))

/**
 * 落としたとき: 画面をすぐに変え、列の並び（絞り込みで出ているもの）を送る. 列を移すときは、
 * そのタスクのプロジェクトに同じ名前のステータスがなければ動かさない.
 */
def drop(s: State, col0: CrossColumn, e: dom.Event): Unit = {
  val key = col0.key
  val col = column(s, key).v.map(_.task)
  Dnd.drop(key, col, e).foreach { (id, after, before) =>
    cards(s).find(_.task.id == id).foreach { moved =>
      val changing = CrossBoard.key(moved.statusName) != key
      val target = allProjects(s).find(_.key == moved.projectKey).flatMap(_.statuses.find(st => CrossBoard.key(st.name) == key))
      if (changing && target.isEmpty) Toasts.show(s"${moved.projectKey} には「${col0.name}」のステータスがありません", error = true)
      else {
      val order = reinsert(col.filterNot(_.id == id).map(_.id), id, after, before)(identity)
      val next = target.fold(moved)(st => moved.copy(statusName = st.name, category = st.category, statusColor = st.color))
      Flip.animate(s.board.v.foreach(b => s.board := Some(b.copy(cards =
        reinsert(b.cards.filterNot(_.task.id == id), next, after, before)(_.task.id)))))
      val status = target.filter(_ => changing).map(_.name)
      Api.crossMove(CrossMoveReq(id, None, order, status)).onComplete {
        case scala.util.Success(_)   => if (status.isDefined) { Store.changed(); load(s) }
        case scala.util.Failure(err) => Toasts.error(err); load(s)
      }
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

/** カードのメニュー: 列の中（出ているカード）で一番上（top）・一番下へ動かす（並びは全員で共有する優先順位）. */
def toEdge(s: State, c: CrossCardDto, top: Boolean): Unit = {
  val others = column(s, CrossBoard.key(c.statusName)).v.map(_.task.id).filterNot(_ == c.task.id)
  if (others.nonEmpty) {
    val order = if (top) c.task.id :: others else others :+ c.task.id
    val (after, before) = if (top) (None, others.headOption) else (others.lastOption, None)
    Flip.animate(s.board.v.foreach(b => s.board := Some(b.copy(cards =
      reinsert(b.cards.filterNot(_.task.id == c.task.id), c, after, before)(_.task.id)))))
    Api.crossMove(CrossMoveReq(c.task.id, None, order)).failed.foreach { err => Toasts.error(err); load(s) }
  }
}

def dragAttr(s: State, r: DndRow): String = if (card(s, r).exists(_.editable)) "true" else "false"

/** カードのクリック: エージェントは詳細をモーダルで、"ユーザ"は窓口の画面で開く（ドラッグの直後は無視）. */
def open(s: State, r: DndRow): Unit = if (!Dnd.recentlyDropped) card(s, r).foreach { c =>
  if (c.agent) s.opened := Some(c.task.key) else Router.go("/help/t/" + c.task.key)
}

def closeTask(s: State): Unit = { s.opened := None; load(s) }
def colClass(key: String) = Dnd.zoneClass(key, "col")
</script>

<template>
  <div class="page wide xboard">
    <div class="row head">
      <h1>全体ボード</h1>
      <span class="muted small">参加しているすべてのプロジェクトのタスク（バックログは除く）。列の中の並びは優先順位として全員で共有されます。</span>
    </div>
    <div class="filters">
      <input type="search" v-model="s.q" placeholder="絞り込み" class="fq">
      <div class="avatars">
        <button :class='whoClass(s, "")' @click='setWho(s, "")'>全員</button>
        <button :class='whoClass(s, "me")' @click='setWho(s, "me")' title="自分が担当のタスクだけ">👤 自分</button>
        <button :class='whoClass(s, "none")' @click='setWho(s, "none")'>未割り当て</button>
      </div>
      <Combo :live="Some(people(s))" :value="personValue(s)" clearLabel="担当者を選ぶ…" :small="true" :onChange='v => setWho(s, if (v.isEmpty) "me" else v)' />
      <div class="projs">
        <span v-for="k in s.projects" :key="k" class="chip active pchip">{{ projectName(s, k) }}<button class="x" title="絞り込みから外す" @click="removeProject(s, k)">×</button></span>
        <Combo :live="Some(projectOpts(s))" value="" :keep="false" :small="true"
          :placeholder='if (s.projects.v.isEmpty) "すべてのプロジェクト（＋ で絞る）" else "＋ プロジェクトを追加"' :onChange="v => addProject(s, v)" />
        <button v-if="s.projects.mapC(_.nonEmpty)" class="ghost small" @click="clearProjects(s)">すべてに戻す</button>
      </div>
      <span class="grow"></span>
      <span class="muted small">{{ doneNote(s) }}</span>
      <button :class='if (s.colsOpen.v) "small colbtn active" else "small colbtn"' @click="s.colsOpen := !s.colsOpen.v">⚙ 列の設定<span class="muted">{{ hiddenNote(s) }}</span></button>
    </div>
    <div v-if="s.colsOpen" class="card colset">
      <div class="row chead"><b class="small">列の並びと表示</b><span class="muted small">‹ › で並べ替え、チェックで表示（この端末に覚えます）</span>
        <button class="ghost small" @click="resetColumns(s)">既定に戻す</button></div>
      <ol>
        <li v-for="ci in orderedColumns(s).mapC(_.zipWithIndex)" :key="ci._1.key" :class='if (s.hidden.v.contains(ci._1.key)) "cpill off" else "cpill"'>
          <button class="mv" @click="moveColumn(s, ci._2, -1)" title="左へ">‹</button>
          <label class="check"><input type="checkbox" :checked="isShown(s, ci._1.key)" @change="toggleColumn(s, ci._1.key, Dom.checked(event))">
            <span class="swatch" :style='"background:" + ci._1.color'></span>{{ ci._1.name }}</label>
          <button class="mv" @click="moveColumn(s, ci._2, 1)" title="右へ">›</button>
        </li>
      </ol>
    </div>
    <p v-if="truncated(s)" class="muted small">カードが多いため、一部だけを出しています。プロジェクトで絞ってください。</p>
    <p v-if="isEmpty(s)" class="muted">条件に合うタスクはありません</p>
    <div class="board">
      <div class="cols">
        <section v-for="c in columns(s)" :key="c.key" :class="colClass(c.key)" :style="colStyle(c)" @dragover="Dnd.over(c.key, event)" @drop="drop(s, c, event)">
          <header class="col-head">{{ c.name }} <span class="muted">{{ count(s, c.key) }}</span></header>
          <div class="cards">
            <div v-for="r in rows(s, c.key)" :key="r.key" :class="Dnd.cls(r)" :data-task="r.id" :style="Dnd.gapStyle(r)"
              :draggable="dragAttr(s, r)" @dragstart="startDrag(s, r, c.key, event)" @dragend="Dnd.end()" @click="open(s, r)">
              <template v-for="c in card(s, r).toList" :key="c.task.id">
                <div class="pline small"><span class="pkey">{{ c.projectKey }}</span><span class="muted">{{ c.statusName }}</span><span v-if="!c.agent" class="muted">· 問い合わせ</span></div>
                <TaskCard :task="c.task" :meta="None" :editable="c.editable && c.agent" :onChanged="_ => load(s)"
                  :reorder="Option.when(c.editable && c.agent)(top => toEdge(s, c, top))" />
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
.projs { display: flex; gap: .3rem; align-items: center; flex-wrap: wrap; }
.projs .combo { min-width: 14rem; }
.pchip { display: inline-flex; align-items: center; gap: .2rem; }
.pchip .x { all: unset; cursor: pointer; padding: 0 .15rem; opacity: .7; }
.pchip .x:hover { opacity: 1; }
.colbtn { white-space: nowrap; }
.colset { width: fit-content; max-width: 100%; margin: 0 0 .8rem auto; padding: .5rem .7rem; }
.chead { gap: .6rem; align-items: baseline; flex-wrap: wrap; }
.colset ol { list-style: none; padding: 0; margin: .4rem 0 0; display: flex; flex-wrap: wrap; gap: .3rem; }
.cpill { display: inline-flex; align-items: center; gap: .1rem; border: 1px solid var(--line); border-radius: 999px; padding: .1rem .2rem;
  font-size: .85rem; background: var(--bg); }
.cpill.off { opacity: .55; }
.cpill .check { padding: 0 .2rem; }
.mv { all: unset; cursor: pointer; padding: 0 .3rem; border-radius: 999px; color: var(--muted); line-height: 1.4; }
.mv:hover { background: var(--hover); color: var(--fg); }
.check { display: inline-flex; align-items: center; gap: .35rem; cursor: pointer; }
.swatch { width: .7rem; height: .7rem; border-radius: 3px; display: inline-block; }
@media (max-width: 720px) { .cols { grid-auto-columns: 82vw; } .fq { width: 100%; } .projs .combo { min-width: 0; flex: 1 1 12rem; } }
</style>
