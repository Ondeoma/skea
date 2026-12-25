<script lang="scala">
import skea.web.*
import io.circe.Json
import io.circe.syntax.*
import org.scalajs.dom
import skea.shared.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

// カードの「⋯」メニューの本体（App に 1 つだけ置く. 開くのは CardMenu のボタン → CardMenus.current）.
// ボード・全体ボード・バックログのカードから、開かずにすぐ変える.
// 移動（スプリント）・ステータス・リンクとキーのコピー・タスクのリンク・親・ラベル・削除.
// 開いたときに、そのタスクのプロジェクトの情報（ステータス・ラベル・スプリント）を読む（全体ボードのように、ほかのプロジェクトのカードもあるため）.
// editable でなければ、コピーだけを出す. 変えたら onChanged を呼ぶ（画面を読み直す）.
type Props = CardMenuReq

case class State(open: RV[Boolean] = RV(false),
                 page: RV[String] = RV("main"),
                 meta: RV[Option[ProjectMetaDto]] = RV(None),
                 linkKind: RV[String] = RV(LinkKind.taskKinds.headOption.getOrElse("")),
                 linkKey: RV[String] = RV(""),
                 parentKey: RV[String] = RV(""),
                 // ラベルの付け外しは続けてできるように、メニューの中で今のラベルを覚える
                 labelIds: RV[Option[List[java.util.UUID]]] = RV(None))

def initState() = State()

/** 開いたら、最初の項目に戻し、そのプロジェクトの情報を読む. */
def mounted(s: State): Unit =
  watch(CardMenus.current, false)((_, r) => r.foreach { m =>
    s.page := "main"; s.labelIds := None; s.linkKey := ""; s.parentKey := ""
    if (m.editable) loadMeta(s, m)
  })

/** 閉じる. ラベルを変えていたら、ここで画面を読み直す（変えるたびに読み直すと、カードが描き直されてメニューが閉じるため）. */
def close(s: State, props: Props): Unit = {
  val changed = s.labelIds.v.isDefined
  CardMenus.current := None; s.page := "main"; s.labelIds := None
  if (changed) { Store.changed(); props.onChanged(()) }
}

def loadMeta(s: State, props: Props): Unit = Store.meta.v.filter(_.project.id == props.task.projectId) match {
  case Some(m) => s.meta := Some(m)
  case None    => if (!s.meta.v.exists(_.project.id == props.task.projectId)) Api.meta(props.task.projectId).foreach(m => s.meta := Some(m))
}

/** メニューの中のクリックはカードに伝えない（カードを開かない）. */
def stop(e: dom.Event): Unit = e.stopPropagation()
def go(s: State, page: String, e: dom.Event): Unit = { e.stopPropagation(); s.page := page }

def done(s: State, props: Props, msg: String): Unit = {
  s.labelIds := None; close(s, props); Toasts.show(msg); Store.changed(); props.onChanged(())
}

def patch(s: State, props: Props, msg: String, kv: (String, Json)*): Unit =
  Toasts.report(Api.updateTask(props.task.id, Json.obj((kv :+ ("version" -> props.task.version.asJson))*)))(_ => done(s, props, msg))

// ---------------------------------------------------------------- 各項目

def statuses(s: State) = s.meta.mapC(_.toList.flatMap(_.statuses))
def setStatus(s: State, props: Props, st: StatusDto): Unit =
  if (st.id != props.task.statusId) patch(s, props, s"「${st.name}」にしました", "statusId" -> st.id.toString.asJson) else close(s, props)

/** 移動の先（スプリントを自動で管理する窓口では出さない）: 完了していないスプリントとバックログ. */
def canMove(s: State, props: Props) = s.meta.mapC(m => props.reorder.isDefined || m.exists(!_.project.fixedSprint))
def sprintMove(s: State) = s.meta.mapC(_.exists(m => !m.project.fixedSprint))
def reorder(s: State, props: Props, top: Boolean): Unit = { props.reorder.foreach(_(top)); close(s, props) }
def sprints(s: State) = s.meta.mapC(_.toList.flatMap(_.sprints).filter(_.state != "closed"))
def moveTo(s: State, props: Props, sp: Option[SprintDto]): Unit =
  if (sp.map(_.id) == props.task.sprintId) close(s, props)
  else patch(s, props, sp.fold("バックログに移しました")(x => s"「${x.name}」に移しました"), "sprintId" -> sp.map(_.id.toString).asJson)
def here(props: Props, id: Option[java.util.UUID]): String = if (props.task.sprintId == id) "✓ " else ""

def labels(s: State) = s.meta.mapC(_.toList.flatMap(_.labels))
def labelOn(s: State, props: Props, l: LabelDto) = s.labelIds.mapC(_.getOrElse(props.task.labelIds).contains(l.id))
/** ラベルを付け外しする（続けて変えるので版は送らない. ラベルの集合をそのまま送る）. */
def toggleLabel(s: State, props: Props, l: LabelDto, on: Boolean): Unit = {
  val cur = s.labelIds.v.getOrElse(props.task.labelIds)
  val ids = if (on) (cur :+ l.id).distinct else cur.filterNot(_ == l.id)
  s.labelIds := Some(ids)
  Toasts.report(Api.updateTask(props.task.id, Json.obj("labelIds" -> ids.map(_.toString).asJson)))(_ => ())
}

def copy(s: State, props: Props, text: String, msg: String): Unit = {
  sbirds.web.Dom.copy(text, msg); close(s, props)
}
def link(props: Props): String = dom.window.location.origin + "/tasks/" + props.task.key

val linkKinds: List[Opt] = LinkKind.taskKinds.map(k => Opt(k, LinkKind.label(k)))
def addLink(s: State, props: Props): Unit = {
  val key = s.linkKey.v.trim.toUpperCase
  if (key.nonEmpty)
    Toasts.report(Api.postUnit(s"/api/tasks/${props.task.id}/links", CreateLinkReq(s.linkKind.v, Some(key), None, None).asJson)) { _ =>
      s.linkKey := ""; done(s, props, s"$key とリンクしました")
    }
}

/** 親を変える（キーで指定. 空なら外す）. */
def setParent(s: State, props: Props): Unit = {
  val key = s.parentKey.v.trim.toUpperCase
  if (key.isEmpty) clearParent(s, props)
  else Toasts.report(Api.task(key))(d => { s.parentKey := ""; patch(s, props, s"親を $key にしました", "parentId" -> d.task.id.toString.asJson) })
}
def clearParent(s: State, props: Props): Unit = patch(s, props, "親を外しました", "parentId" -> Json.Null)

/** 別のプロジェクトへ移すダイアログを開く. */
def transfer(s: State, props: Props): Unit = {
  close(s, props)
  Store.transfer := Some(TransferReq(props.task, _ => props.onChanged(())))
}

def remove(s: State, props: Props): Unit = {
  close(s, props)
  Dialog.confirm(s"${props.task.key}「${props.task.title}」を削除しますか？サブタスクも削除されます。", "削除する") {
    Toasts.report(Api.deleteTask(props.task.id))(_ => { Toasts.show(s"${props.task.key} を削除しました"); Store.changed(); props.onChanged(()) })
  }
}

</script>

<template>
  <template v-for="props in CardMenus.current.mapC(_.toList)" :key="props.task.id">
    <div class="cm-bg" @click="close(s, props)" @contextmenu.prevent="close(s, props)"></div>
    <div class="cm-menu" :style="props.pos" @click="stop(event)" @mousedown="stop(event)">
      <template v-if='s.page.mapC(_ == "main")'>
        <template v-if="props.editable">
          <button v-if="canMove(s, props)" class="item" @click='go(s, "move", event)'>作業項目を移動<span>›</span></button>
          <button class="item" @click='go(s, "status", event)'>ステータスを変更<span>›</span></button>
          <hr>
        </template>
        <button class="item" @click='copy(s, props, link(props), "リンクをコピーしました")'>リンクをコピー</button>
        <button class="item" @click='copy(s, props, props.task.key, "キーをコピーしました")'>キーをコピー</button>
        <template v-if="props.editable">
          <hr>
          <button class="item" @click='go(s, "link", event)'>作業項目をリンク<span>›</span></button>
          <button class="item" @click='go(s, "parent", event)'>親を変更<span>›</span></button>
          <button class="item" @click='go(s, "labels", event)'>ラベルを編集<span>›</span></button>
          <button class="item" @click="transfer(s, props)">別のプロジェクトに移動</button>
          <hr>
          <button class="item danger" @click="remove(s, props)">削除</button>
        </template>
      </template>
      <template v-else>
        <button class="item back" @click='go(s, "main", event)'>‹ 戻る</button>
        <hr>
        <p v-if="s.meta.mapC(_.isEmpty)" class="muted small pad">読み込み中…</p>
        <template v-if='s.page.mapC(_ == "move")'>
          <template v-if="props.reorder.isDefined">
            <button class="item" @click="reorder(s, props, true)">一番上に移動</button>
            <button class="item" @click="reorder(s, props, false)">一番下に移動</button>
            <hr v-if="sprintMove(s)">
          </template>
          <template v-if="sprintMove(s)">
          <button v-for="sp in sprints(s)" :key="sp.id" class="item" @click="moveTo(s, props, Some(sp))">{{ here(props, Some(sp.id)) }}{{ sp.name }}<span class="muted small">{{ if (sp.state == "active") "進行中" else "" }}</span></button>
          <button class="item" @click="moveTo(s, props, None)">{{ here(props, None) }}バックログ</button>
          </template>
        </template>
        <template v-if='s.page.mapC(_ == "status")'>
          <button v-for="st in statuses(s)" :key="st.id" class="item" @click="setStatus(s, props, st)">
            <span class="st"><i :style='"background:" + st.color'></i>{{ st.name }}</span><span v-if="st.id == props.task.statusId">✓</span></button>
        </template>
        <template v-if='s.page.mapC(_ == "labels")'>
          <label v-for="l in labels(s)" :key="l.id" class="item check">
            <input type="checkbox" :checked="labelOn(s, props, l)" @change="toggleLabel(s, props, l, event.checked)">
            <span class="label-chip" :style='"background:" + l.color'>{{ l.name }}</span></label>
          <p v-if="computed { s.meta.v.isDefined && labels(s).v.isEmpty }" class="muted small pad">ラベルはまだありません</p>
        </template>
        <form v-if='s.page.mapC(_ == "link")' class="pad form" @submit.prevent="addLink(s, props)">
          <Combo :bind="Some(s.linkKind)" :options="linkKinds" :small="true" />
          <TaskPicker :projectId="props.task.projectId" :projectKey="props.task.key.takeWhile(_ != '-')" :bind="Some(s.linkKey)" :exclude="() => List(props.task.key)" :small="true" :autofocus="true" />
          <button type="submit" class="primary small">リンクする</button>
        </form>
        <form v-if='s.page.mapC(_ == "parent")' class="pad form" @submit.prevent="setParent(s, props)">
          <TaskPicker :projectId="props.task.projectId" :projectKey="props.task.key.takeWhile(_ != '-')" :bind="Some(s.parentKey)" :exclude="() => List(props.task.key)" :small="true" :autofocus="true" placeholder="親の課題を検索" />
          <div class="row"><button type="submit" class="primary small">親にする</button>
            <button v-if="props.task.parentId.isDefined" type="button" class="small" @click="clearParent(s, props)">親を外す</button></div>
        </form>
      </template>
    </div>
  </template>
</template>

<style scoped>
.cm-bg { position: fixed; inset: 0; z-index: 299; cursor: default; }
.cm-menu { position: fixed; z-index: 300; width: 240px; max-height: min(70vh, 460px); overflow-y: auto; background: var(--bg); border: 1px solid var(--line);
  border-radius: 9px; box-shadow: var(--shadow); padding: .3rem; cursor: default; font-size: .88rem; }
.item { all: unset; box-sizing: border-box; width: 100%; display: flex; align-items: center; justify-content: space-between; gap: .5rem;
  padding: .4rem .6rem; border-radius: 6px; cursor: pointer; }
.item:hover, .item:focus-visible { background: var(--hover); }
.item.danger { color: var(--danger); }
.item.back { color: var(--muted); }
.item.check { justify-content: flex-start; }
hr { border: 0; border-top: 1px solid var(--line); margin: .25rem 0; }
.st { display: inline-flex; align-items: center; gap: .4rem; }
.st i { width: .6rem; height: .6rem; border-radius: 50%; display: inline-block; }
.pad { padding: .3rem .5rem; }
.form { display: flex; flex-direction: column; gap: .4rem; }
.form .task-picker { flex: none; }
</style>
