<script lang="scala">
import skea.web.*
import skea.shared.*

import java.util.UUID
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.util.{Failure, Success}

// タスクを別のプロジェクトへ移すダイアログ（Store.transfer に移すタスクを入れると開く）.
// 移す先を選ぶと、引き継げないもの（フィールド・担当者など）を先に見せる.
case class State(pid: RV[String] = RV(""),
                 statusId: RV[String] = RV(""),
                 meta: RV[Option[ProjectMetaDto]] = RV(None),
                 preview: RV[Option[TransferPreviewDto]] = RV(None),
                 error: RV[String] = RV(""),
                 act: ActionState)

def initState() = State(act = useAction())

def mounted(s: State): Unit = watch(Store.transfer, false)((_, _) => reset(s))

def reset(s: State): Unit = { s.pid := ""; clear(s) }
def clear(s: State): Unit = { s.statusId := ""; s.meta := None; s.preview := None; s.error := "" }
def close(): Unit = Store.transfer := None

/** 移せる先: 編集できる、今とは別のプロジェクト. */
def destinations(r: TransferReq): List[Opt] =
  Store.projects.v.filter(p => p.id != r.task.projectId && !p.archived && Roles.rank(p.role) >= 2)
    .map(p => Opt(p.id.toString, p.name, hint = p.key))

def pick(s: State, r: TransferReq, v: String): Unit = {
  s.pid := v
  clear(s)
  if (v.nonEmpty) {
    val pid = UUID.fromString(v)
    Api.meta(pid).zip(Api.transferPreview(r.task.id, pid)).onComplete { res =>
      // 読んでいる間に、別の移す先を選び直していたら捨てる
      if (s.pid.v == v) res match {
        case Success((m, p)) => s.meta := Some(m); s.statusId := p.statusId.toString; s.preview := Some(p)
        case Failure(e)      => s.error := e.getMessage
      }
    }
  }
}

def statusOpts(s: State) = s.meta.mapC(m => Opts.statuses(m.toList.flatMap(_.statuses)))

/** 移すと変わること. */
def notes(s: State) = s.preview.mapC(_.toList.flatMap { p =>
  List(
    Option.when(p.subtasks > 0)(s"サブタスク ${p.subtasks} 件も一緒に移ります。"),
    Option.when(p.parent)("今の親タスクからは外れます。"),
    Option.when(p.newLabels.nonEmpty)(s"移動先に無いラベルを作ります: ${p.newLabels.mkString("、")}"),
    Option.when(p.lostFields.nonEmpty)(s"移動先に同じ項目が無いので、値が外れます（履歴には残ります）: ${p.lostFields.mkString("、")}"),
    Option.when(p.lostAssignees.nonEmpty)(s"移動先のメンバーではないので、担当から外れます: ${p.lostAssignees.mkString("、")}"),
    Option.when(p.dependencies > 0)(s"移さないタスクとの依存関係 ${p.dependencies} 件が外れます。"),
    Option.when(p.watchers > 0)(s"移動先を見られないウォッチャー ${p.watchers} 人が外れます。"),
    Option.when(p.shares > 0)(s"問い合わせの共有 ${p.shares} 件が外れます。"),
    Option.when(p.hidden > 0)(s"窓口へ移すので、これまでのコメント・添付 ${p.hidden} 件は内部（🔒）になり、問い合わせの相手には見えません。後から 1 つずつ公開にできます。")
  ).flatten
})
def sprintNote(s: State): String =
  if (s.meta.v.exists(_.project.fixedSprint)) "移動先のボードに入ります。" else "移動先のバックログに入ります（スプリントは外れます）。"

def submit(s: State, r: TransferReq): Unit = if (s.preview.v.isDefined) {
  s.error := ""
  val req = TransferTaskReq(UUID.fromString(s.pid.v), Option(s.statusId.v).filter(_.nonEmpty).map(UUID.fromString), Some(r.task.version))
  s.act.run(Api.transferTask(r.task.id, req)).onComplete {
    case Success(t) =>
      close()
      Toasts.show(s"${r.task.key} を移しました。新しいIDは ${t.key} です", Some(s"/tasks/${t.key}"))
      Store.changed()
      r.onDone(t)
    case Failure(e) => s.error := e.getMessage
  }
}
</script>

<template>
  <Modal v-if="Store.transfer.mapC(_.isDefined)" :onClose="_ => close()">
    <div v-for="r in Store.transfer.mapC(_.toList)" :key="r.task.id">
      <form @submit.prevent="submit(s, r)">
        <h2>別のプロジェクトに移動</h2>
        <p class="what"><span class="key">{{ r.task.key }}</span> {{ r.task.title }}</p>
        <p v-if="destinations(r).isEmpty" class="muted">移動できるプロジェクトがありません（移動先の編集権限が必要です）。</p>
        <template v-else>
          <div class="field"><span>移動先のプロジェクト</span>
            <Combo :options="destinations(r)" placeholder="プロジェクトを選ぶ（名前・キーで検索）" :onChange="v => pick(s, r, v)" />
          </div>
          <template v-if="s.preview.mapC(_.isDefined)">
            <div class="field"><span>移動後のステータス</span><Combo :bind="Some(s.statusId)" :live="Some(statusOpts(s))" /></div>
            <ul class="notes small">
              <li>タスクIDは新しくなります。今のID（{{ r.task.key }}）のリンクからも開けます。</li>
              <li>{{ sprintNote(s) }}</li>
              <li v-for="n in notes(s)" :key="n">{{ n }}</li>
            </ul>
          </template>
        </template>
        <p v-if="s.error.mapC(_.nonEmpty)" class="error">{{ s.error }}</p>
        <div class="actions">
          <button type="button" @click="close()">キャンセル</button>
          <button type="submit" class="primary" :disabled="computed { s.act.busy.v || s.preview.v.isEmpty }">移動する</button>
        </div>
      </form>
    </div>
  </Modal>
</template>

<style scoped>
.what { overflow-wrap: anywhere; }
.notes { margin: .4rem 0 0; padding: .6rem .8rem .6rem 1.8rem; background: var(--side); border: 1px solid var(--line); border-radius: 8px; }
.notes li { overflow-wrap: anywhere; }
.notes li + li { margin-top: .25rem; }
</style>
