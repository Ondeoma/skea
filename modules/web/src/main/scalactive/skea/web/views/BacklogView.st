<script lang="scala">
import skea.web.*
import io.circe.syntax.*
import org.scalajs.dom
import skea.shared.*
import skea.web.parts.*

import java.util.UUID
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

// バックログ: スプリントごとのタスクと、スプリントに入っていないタスク（ドラッグでスプリント間・順序を移動）.
// 行のチェックボックスで選び（Shift で範囲）、選んだものをまとめてドラッグ・移動できる. スプリントは折りたためる
case class State(data: RV[Option[BacklogDto]] = RV(None),
                 selected: RV[Set[UUID]] = RV(Set.empty),
                 anchor: RV[Option[UUID]] = RV(None),
                 folded: RV[Set[String]] = RV(Set.empty),
                 editing: RV[Option[Option[SprintDto]]] = RV(None),
                 name: RV[String] = RV(""),
                 goal: RV[String] = RV(""),
                 start: RV[String] = RV(""),
                 end: RV[String] = RV(""),
                 q: RV[String] = RV(""),
                 origin: RV[String] = RV(""))

// 絞り込みは URL のクエリに持つ（リロードで同じ状態に戻す）
def initState() = State(q = RV(UrlState.getOr("q", "")), origin = RV(UrlState.getOr("origin", "")))

def pid: Option[UUID] = Store.meta.v.map(_.project.id)

def load(s: State): Unit = pid.foreach(p => Api.backlog(p).foreach(b => s.data := Some(b)))

def mounted(s: State): Unit = {
  pageTitle("バックログ")
  s.folded := pid.map(p => Prefs.get(s"backlog.folded.$p", "").split(",").filter(_.nonEmpty).toSet).getOrElse(Set.empty)
  load(s)
  watch(Store.tick, false)((_, _) => load(s))
  watch(computed { (s.q.v, s.origin.v) }, false)((_, v) => UrlState.set(List("q" -> v._1, "origin" -> v._2)))
}

/** 区分（スプリント、None はバックログ）ごとのタスク. */
def tasksOf(s: State, sprint: Option[UUID]) = computed {
  s.data.v.toList.flatMap(_.tasks).filter(t =>
    t.sprintId == sprint && Fmt.taskMatches(t, s.q.v) && BoardCond.originOk(s.origin.v, t.inquiry))
}
/** 件数（ヘルプデスクでは、うち問い合わせの数も）. */
def summary(s: State, sprint: Option[UUID]) = computed {
  val ts = s.data.v.toList.flatMap(_.tasks).filter(_.sprintId == sprint)
  val inq = ts.count(_.inquiry)
  s"${ts.size} 件" + (if (Store.helpdesk.v && inq > 0) s"（うち問い合わせ ${inq} 件）" else "")
}
val originOpts: List[Opt] = Opt.of(BoardCond.origins)
def sprints(s: State) = s.data.mapC(_.map(_.sprints).getOrElse(Nil))
/** 区分の並び（スプリント → バックログ. None がバックログ）. */
def zones(s: State) = s.data.mapC(d => d.toList.flatMap(_.sprints).map(Some(_)) :+ None)
def zoneId(z: Option[SprintDto]): Option[UUID] = z.map(_.id)
def hasActive(s: State) = s.data.mapC(_.exists(_.sprints.exists(_.state == "active")))

// ---------------------------------------------------------------- ドラッグ＆ドロップ

def zone(sprint: Option[UUID]): String = sprint.map(_.toString).getOrElse("backlog")

def rows(s: State, sprint: Option[UUID]) = computed { Dnd.rows(zone(sprint), tasksOf(s, sprint).v) }

def drop(s: State, sprint: Option[UUID], e: dom.Event): Unit = {
  val all = s.data.v.toList.flatMap(_.tasks).filter(_.sprintId == sprint)
  Dnd.drop(zone(sprint), tasksOf(s, sprint).v, e).foreach { (id, after0, before) =>
    // 選んだ行をつかんだら、選んだものをまとめて動かす
    if (s.selected.v.contains(id) && s.selected.v.size > 1) moveAll(s, sprint, picked(s), before)
    else {
      val after = after0.orElse(before.flatMap(b => all.takeWhile(_.id != b).filterNot(_.id == id).lastOption.map(_.id)))
      Flip.animate(s.data.v.foreach(b => s.data := Some(b.copy(tasks = Dnd.reinsert(b.tasks, id, after, before)(_.copy(sprintId = sprint))))))
      Api.moveTask(id, MoveTaskReq(None, sprint, Option.when(sprint.isEmpty)(true), after, before)).failed.foreach { err => Toasts.error(err); load(s) }
    }
  }
}

/** 行のメニュー: 区分（スプリント・バックログ）の中で一番上（top）・一番下へ動かす. */
def toEdge(s: State, t: TaskDto, top: Boolean): Unit = {
  val others = s.data.v.toList.flatMap(_.tasks).filter(x => x.sprintId == t.sprintId && x.id != t.id)
  val (after, before) = if (top) (None, others.headOption.map(_.id)) else (others.lastOption.map(_.id), None)
  if (after.isDefined || before.isDefined) {
    Flip.animate(s.data.v.foreach(b => s.data := Some(b.copy(tasks = Dnd.reinsert(b.tasks, t.id, after, before)(identity)))))
    Api.moveTask(t.id, MoveTaskReq(None, t.sprintId, Option.when(t.sprintId.isEmpty)(true), after, before)).failed.foreach { err =>
      Toasts.error(err); load(s)
    }
  }
}

/** 選んだタスクを、画面の並び（スプリント → バックログ、区分の中は順に）で. */
def picked(s: State): List[UUID] = {
  val sel = s.selected.v
  val order = s.data.v.toList.flatMap(d => d.sprints.map(sp => Some(sp.id)) :+ None)
  order.flatMap(z => s.data.v.toList.flatMap(_.tasks).filter(t => t.sprintId == z && sel(t.id)).map(_.id))
}

/**
 * まとめて動かす: moving を順に、before の前（None なら末尾）へ入れる（サーバーへも順に送る. 間に動かすタスク同士は並びを保つ）.
 * 動かしたら選択を外す.
 */
def moveAll(s: State, sprint: Option[UUID], moving: List[UUID], before0: Option[UUID]): Unit = {
  val mv = moving.toSet
  val zone = s.data.v.toList.flatMap(_.tasks).filter(_.sprintId == sprint)
  // 落とした位置の後ろが動かすタスクなら、その先の動かさないタスクの前に入れる
  val before = before0.flatMap(b => zone.dropWhile(_.id != b).find(t => !mv(t.id)).map(_.id))
  val rest = zone.filterNot(t => mv(t.id))
  val after0 = before.fold(rest.lastOption.map(_.id))(b => rest.takeWhile(_.id != b).lastOption.map(_.id))
  val steps = moving.foldLeft((after0, List.empty[(UUID, Option[UUID])])) { case ((after, acc), id) => (Some(id), acc :+ (id -> after)) }._2
  Flip.animate(s.data.v.foreach(b => s.data := Some(b.copy(tasks = steps.foldLeft(b.tasks) { case (ts, (id, after)) =>
    Dnd.reinsert(ts, id, after, before)(_.copy(sprintId = sprint))
  }))))
  s.selected := Set.empty
  s.anchor := None
  // 順に送る（前のタスクの位置を基準にするため）
  val done = steps.foldLeft(scala.concurrent.Future.successful(()): scala.concurrent.Future[Unit]) { case (f, (id, after)) =>
    f.flatMap(_ => Api.moveTask(id, MoveTaskReq(None, sprint, Option.when(sprint.isEmpty)(true), after, before)).map(_ => ()))
  }
  done.failed.foreach { err => Toasts.error(err); load(s) }
  done.foreach(_ => if (moving.size > 1) Toasts.show(s"${moving.size} 件を移動しました"))
}

/** 選んだタスクを、区分（スプリント・バックログ）の末尾へまとめて動かす（移動先の選択から）. */
def moveTo(s: State, v: String): Unit = if (v.nonEmpty) {
  val sprint = if (v == "backlog") None else Some(UUID.fromString(v))
  val moving = picked(s)
  if (moving.nonEmpty) moveAll(s, sprint, moving, None)
}
def destOpts(s: State) = s.data.mapC(d => Opt.of(d.toList.flatMap(_.sprints).map(sp => sp.id.toString -> sp.name) :+ ("backlog" -> "バックログ")))

// ---------------------------------------------------------------- 選択

def isSel(s: State, t: TaskDto) = s.selected.mapC(_.contains(t.id))
def selCount(s: State) = s.selected.mapC(_.size)
def hasSel(s: State) = s.selected.mapC(_.nonEmpty)

/** チェックボックス: 切り替える. Shift を押していれば、前に選んだ行からここまで（同じ区分の表示中の行）を同じ状態にする. */
def pick(s: State, sprint: Option[UUID], t: TaskDto, e: dom.Event): Unit = {
  val on = !s.selected.v.contains(t.id)
  val list = tasksOf(s, sprint).v.map(_.id)
  val range = s.anchor.v.filter(_ => e.asInstanceOf[dom.MouseEvent].shiftKey).map(a => (list.indexOf(a), list.indexOf(t.id))) match {
    case Some((i, j)) if i >= 0 && j >= 0 => list.slice(math.min(i, j), math.max(i, j) + 1)
    case _ => List(t.id)
  }
  s.selected := (if (on) s.selected.v ++ range else s.selected.v -- range)
  s.anchor := Some(t.id)
}

/** 区分の表示中の行をすべて選ぶ・外す. */
def pickAll(s: State, sprint: Option[UUID]): Unit = {
  val ids = tasksOf(s, sprint).v.map(_.id).toSet
  s.selected := (if (ids.nonEmpty && ids.subsetOf(s.selected.v)) s.selected.v -- ids else s.selected.v ++ ids)
}
def allPicked(s: State, sprint: Option[UUID]) = computed {
  val ids = tasksOf(s, sprint).v.map(_.id)
  ids.nonEmpty && ids.forall(s.selected.v.contains)
}
def clearSel(s: State): Unit = { s.selected := Set.empty; s.anchor := None }

/** チェックボックスの周りのクリックは何もしない（押し損ねてタスクを開かないように）. */
def noop(): Unit = ()

/** ドラッグ中の、いっしょに動く行（選んだ行）を薄くする. */
def rowCls(s: State, r: DndRow) = computed {
  val base = Dnd.cls(r).v
  r.task.filter(t => Dnd.drag.v.exists(d => d.id != t.id && s.selected.v.contains(d.id)) && s.selected.v.contains(t.id))
    .fold(base)(_ => base + " riding")
}

// ---------------------------------------------------------------- 折りたたみ

def zoneKey(sprint: Option[UUID]): String = zone(sprint)
def isOpen(s: State, sprint: Option[UUID]) = s.folded.mapC(!_.contains(zoneKey(sprint)))
def foldIcon(s: State, sprint: Option[UUID]) = s.folded.mapC(f => if (f.contains(zoneKey(sprint))) "▸" else "▾")
def fold(s: State, sprint: Option[UUID]): Unit = {
  val k = zoneKey(sprint)
  s.folded := (if (s.folded.v(k)) s.folded.v - k else s.folded.v + k)
  pid.foreach(p => Prefs.set(s"backlog.folded.$p", s.folded.v.mkString(",")))
}

def open(r: DndRow): Unit = if (!Dnd.recentlyDropped) r.task.foreach(t => Router.go("/tasks/" + t.key))

def zoneClass(sprint: Option[UUID]) = Dnd.zoneClass(zone(sprint), "zone")

// ---------------------------------------------------------------- スプリントの操作

def edit(s: State, sp: Option[SprintDto]): Unit = {
  s.name := sp.map(_.name).getOrElse(s"スプリント ${s.data.v.map(_.sprints.size + 1).getOrElse(1)}")
  s.goal := sp.map(_.goal).getOrElse("")
  s.start := sp.flatMap(_.startDate).getOrElse("")
  s.end := sp.flatMap(_.endDate).getOrElse("")
  s.editing := Some(sp)
}

def save(s: State): Unit = pid.foreach { p =>
  val r = SprintReq(s.name.v.trim, Some(s.goal.v), Option(s.start.v).filter(_.nonEmpty), Option(s.end.v).filter(_.nonEmpty))
  val f = s.editing.v.flatten match {
    case Some(sp) => Api.putUnit(s"/api/projects/$p/sprints/${sp.id}", r.asJson)
    case None     => Api.post[SprintDto](s"/api/projects/$p/sprints", r.asJson).map(_ => ())
  }
  Toasts.report(f) { _ => s.editing := None; Store.reloadMeta(); load(s) }
}

def start(s: State, sp: SprintDto): Unit = pid.foreach { p =>
  Toasts.report(Api.post[SprintDto](s"/api/projects/$p/sprints/${sp.id}/start")) { _ =>
    Toasts.show(s"「${sp.name}」を開始しました", Store.meta.v.map(m => s"/p/${m.project.key}/board"))
    Store.reloadMeta(); load(s)
  }
}

def remove(s: State, sp: SprintDto): Unit = pid.foreach { p =>
  Dialog.confirm(s"「${sp.name}」を削除しますか？（タスクはバックログに戻ります）") {
    Toasts.report(Api.delete(s"/api/projects/$p/sprints/${sp.id}")) { _ => Store.reloadMeta(); load(s) }
  }
}

def create(): Unit = pid.foreach(p => Store.createDialog := Some((p, None)))
def stateLabel(sp: SprintDto): String = if (sp.state == "active") "進行中" else "計画中"
def dates(sp: SprintDto): String = (sp.startDate, sp.endDate) match {
  case (None, None) => ""
  case (a, b)       => s"${a.map(Fmt.day).getOrElse("")} 〜 ${b.map(Fmt.day).getOrElse("")}"
}
def editTitle(s: State) = s.editing.mapC(e => if (e.flatten.isDefined) "スプリントを編集" else "スプリントを作成")
</script>

<template>
  <div class="page">
    <div class="row head">
      <input type="search" v-model="s.q" placeholder="絞り込み">
      <Combo v-if="Store.helpdesk" :bind="Some(s.origin)" :options="originOpts" clearLabel="すべての作成元" :small="true" />
      <span class="grow"></span>
      <button v-if="Store.canEdit" @click="edit(s, None)">＋ スプリントを作成</button>
    </div>
    <div v-if="hasSel(s)" class="row selbar">
      <b>{{ selCount(s) }} 件を選択中</b>
      <span class="muted small">チェックした行をドラッグするとまとめて動きます</span>
      <span class="grow"></span>
      <Combo :options="destOpts(s).v" value="" placeholder="移動先を選ぶ…" :small="true" :onChange="v => moveTo(s, v)" />
      <button class="ghost small" @click="clearSel(s)">選択を外す</button>
    </div>
    <section v-for="z in zones(s)" :key="zone(zoneId(z))" :class="zoneClass(zoneId(z))" @dragover="Dnd.over(zone(zoneId(z)), event)" @drop="drop(s, zoneId(z), event)">
      <header class="row zhead">
        <button class="ghost small fold" :title='"折りたたむ・開く"' @click="fold(s, zoneId(z))">{{ foldIcon(s, zoneId(z)) }}</button>
        <span v-if="Store.canEdit" class="selcell" @click.stop="noop()"><input type="checkbox" class="sel" title="この区分の行をすべて選ぶ" :checked="allPicked(s, zoneId(z)).v" @click.stop="pickAll(s, zoneId(z))"></span>
        <template v-if="z.isDefined">
          <b class="zname" @click="fold(s, zoneId(z))">{{ z.get.name }}</b>
          <span :class='if (z.get.state == "active") "badge cat-in_progress" else "badge"'>{{ stateLabel(z.get) }}</span>
          <span class="muted small">{{ dates(z.get) }}</span>
          <span class="muted small">{{ summary(s, zoneId(z)) }}</span>
          <span class="grow"></span>
          <button v-if='Store.canEdit.v && z.get.state == "planned"' class="small" :disabled="hasActive(s)" @click="start(s, z.get)">開始</button>
          <button v-if="Store.canEdit" class="ghost small" @click="edit(s, z)">編集</button>
          <button v-if='Store.canEdit.v && z.get.state != "active"' class="ghost small" @click="remove(s, z.get)">削除</button>
        </template>
        <template v-else>
          <b class="zname" @click="fold(s, None)">バックログ</b>
          <span class="muted small">{{ summary(s, None) }}</span>
          <span class="grow"></span>
          <button v-if="Store.canEdit" class="small" @click="create()">＋ タスク</button>
        </template>
      </header>
      <template v-if="isOpen(s, zoneId(z))">
        <div v-if="z.exists(_.goal.nonEmpty)" class="muted small goal">🎯 {{ z.map(_.goal).getOrElse("") }}</div>
        <div class="rows">
          <div v-for="r in rows(s, zoneId(z))" :key="r.key" :class="rowCls(s, r)" :data-task="r.id" :style="Dnd.gapStyle(r)"
            :draggable='if (r.task.isDefined) "true" else "false"' @dragstart="r.task.foreach(t => Dnd.start(t, zone(zoneId(z)), tasksOf(s, zoneId(z)).v, event))"
            @dragend="Dnd.end()" @click="open(r)">
            <div v-if="r.task.isDefined" class="brow">
              <span v-if="Store.canEdit" class="selcell" @click.stop="noop()"><input type="checkbox" class="sel" :checked="isSel(s, r.task.get).v" @click.stop="pick(s, zoneId(z), r.task.get, event)"></span>
              <TaskRow :task="r.task.get" :editable="Store.canEdit.v" :reorder="Some(top => toEdge(s, r.task.get, top))" />
            </div>
          </div>
          <div v-if="tasksOf(s, zoneId(z)).mapC(_.isEmpty)" class="muted small hint">{{ if (z.isDefined) "タスクをここへドラッグして計画します" else "バックログは空です" }}</div>
        </div>
      </template>
    </section>
    <Modal v-if="s.editing.mapC(_.isDefined)" :onClose="_ => s.editing := None">
      <form @submit.prevent="save(s)">
          <h2>{{ editTitle(s) }}</h2>
          <label class="field"><span>名前</span><input type="text" v-model="s.name"></label>
          <label class="field"><span>ゴール</span><input type="text" v-model="s.goal"></label>
          <div class="row">
            <label class="field grow"><span>開始日</span><input type="date" v-model="s.start"></label>
            <label class="field grow"><span>終了日</span><input type="date" v-model="s.end"></label>
          </div>
          <div class="actions save-actions"><button type="button" @click="s.editing := None">キャンセル</button><button type="submit" class="primary">保存</button></div>
        </form>
    </Modal>
  </div>
</template>

<style scoped>
.head { margin-bottom: 1rem; }
.zone { border: 2px solid transparent; background: var(--col); border-radius: 10px; padding: .6rem; margin-bottom: 1rem; }
.zone.over { border-color: var(--accent); }
.zone header { margin-bottom: .4rem; }
.goal { margin: -.2rem 0 .4rem; }
.rows { display: flex; flex-direction: column; gap: 2px; }
.hint { padding: .6rem; text-align: center; }
.zhead { align-items: center; }
.zname { cursor: pointer; }
.fold { width: 1.6rem; padding: 0; }
.brow { display: flex; align-items: stretch; }
/* チェックボックスの周り（行の高さいっぱい・左右に余白）は、クリックしてもタスクを開かない */
.selcell { flex: none; display: flex; align-items: center; padding: 0 .55rem 0 .3rem; cursor: default; }
.brow > :last-child { flex: 1; min-width: 0; }
.sel { flex: none; width: 1rem; height: 1rem; cursor: pointer; }
.riding { opacity: .35; }
.selbar { position: sticky; top: 0; z-index: 5; background: var(--card); border: 1px solid var(--accent); border-radius: 8px;
  padding: .4rem .7rem; margin-bottom: .8rem; align-items: center; gap: .6rem; }
</style>
