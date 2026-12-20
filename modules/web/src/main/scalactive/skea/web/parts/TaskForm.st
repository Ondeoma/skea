<script lang="scala">
import skea.web.*
import io.circe.Json
import io.circe.syntax.*
import skea.shared.*

import java.util.UUID
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.util.{Failure, Success}

// タスクの作成フォーム
case class Props(projectId: UUID, parentId: Option[UUID] = None)

case class State(meta: RV[Option[ProjectMetaDto]] = RV(None),
                 audience: RV[List[UserBrief]] = RV(Nil),
                 title: RV[String] = RV(""),
                 statusId: RV[String] = RV(""),
                 assignee: RV[String] = RV(""),
                 sprint: RV[String] = RV(""),
                 start: RV[String] = RV(""),
                 due: RV[String] = RV(""),
                 labels: RV[List[String]] = RV(Nil),
                 fields: RV[Map[String, Json]] = RV(Map.empty),
                 editor: RV[Option[EditorHandle]] = RV(None),
                 more: RV[Boolean] = RV(false),
                 act: ActionState,
                 error: RV[String] = RV(""),
                 keepOpen: RV[Boolean] = RV(false),
                 templates: RV[List[TemplateDto]] = RV(Nil),
                 priority: RV[String] = RV(Priority.Medium),
                 taskType: RV[String] = RV(TaskType.Task),
                 template: RV[Option[TemplateDto]] = RV(None),
                 saving: RV[Boolean] = RV(false),
                 tplName: RV[String] = RV(""),
                 tplShared: RV[Boolean] = RV(false))

def initState() = State(act = useAction())

def mounted(s: State, props: Props): Unit = {
  Toasts.report(Api.meta(props.projectId)) { m =>
    s.meta := Some(m)
    s.statusId := m.statuses.headOption.map(_.id.toString).getOrElse("")
    // 開いているボードのスプリントに入れる（親があれば親と同じにする）
    s.sprint := m.sprints.find(_.state == "active").map(_.id.toString).getOrElse("")
  }
  Store.audience(props.projectId).foreach(s.audience := _)
  if (props.parentId.isEmpty) loadTemplates(s, props)
}

/** プロジェクトのテンプレートと、自分用のテンプレート. */
def loadTemplates(s: State, props: Props): Unit =
  Api.get[List[TemplateDto]](s"/api/projects/${props.projectId}/templates").zip(Api.get[List[TemplateDto]]("/api/me/templates"))
    .foreach((p, m) => s.templates := p ++ m)

/** テンプレートの値を入れる（作成するとテンプレートのサブタスクも作る）. */
def applyTemplate(s: State, id: String): Unit = {
  val t = s.templates.v.find(_.id.toString == id)
  s.template := t
  t.foreach { x =>
    val today = Fmt.today()
    s.title := x.title.replace("{{date}}", today).replace("{{month}}", today.take(7))
    x.statusId.foreach(v => s.statusId := v.toString)
    x.priority.foreach(s.priority := _)
    x.taskType.foreach(s.taskType := _)
    // 自分用のテンプレートはプロジェクトの値を持たないので、選んである値を残す
    if (!x.personal) {
      s.assignee := x.assigneeId.map(_.toString).getOrElse("")
      s.labels := x.labelIds.map(_.toString)
      s.fields := x.fields
    }
    s.due := x.dueInDays.map(d => Fmt.addDays(today, d)).getOrElse("")
    s.editor.v.foreach(_.setJSON(x.description.map(Editor.toJs).getOrElse(null)))
    if (x.labelIds.nonEmpty || x.fields.nonEmpty) s.more := true
  }
}

def close(): Unit = Store.createDialog := None

/** 入力中の内容をテンプレートとして保存する（自分用か、プロジェクトで共有するか）. 期日は今日から何日後かにする. */
def saveTemplate(s: State, props: Props): Unit = {
  val name = s.tplName.v.trim
  if (name.isEmpty || s.title.v.trim.isEmpty) s.error := "テンプレートの名前とタイトルを入力してください"
  else {
    val dueIn = Option(s.due.v).filter(_.nonEmpty).map(d => Fmt.daysBetween(Fmt.today(), d)).filter(_ >= 0)
    val r = TemplateReq(name, s.title.v.trim, s.editor.v.filterNot(_.isEmpty()).map(h => Editor.fromJs(h.getJSON())),
      Option(s.statusId.v).filter(_.nonEmpty).map(UUID.fromString), Option(s.assignee.v).filter(_.nonEmpty).map(UUID.fromString),
      s.labels.v.map(UUID.fromString), s.fields.v.filter((_, v) => !v.isNull), s.template.v.toList.flatMap(_.subtasks), dueIn,
      Some(s.priority.v), Some(s.taskType.v))
    val url = if (s.tplShared.v) s"/api/projects/${props.projectId}/templates" else "/api/me/templates"
    Toasts.report(Api.post[TemplateDto](url, r.asJson)) { _ =>
      s.saving := false
      s.tplName := ""
      Toasts.show(s"テンプレート「$name」を保存しました")
      loadTemplates(s, props)
    }
  }
}

def setField(s: State, id: UUID, v: Json): Unit = s.fields := (if (v.isNull) s.fields.v - id.toString else s.fields.v.updated(id.toString, v))

def submit(s: State, props: Props): Unit = {
  s.error := ""
  if (s.title.v.trim.isEmpty) s.error := "タイトルを入力してください"
  else {
    val desc = s.editor.v.filterNot(_.isEmpty()).map(h => Editor.fromJs(h.getJSON()))
    val r = CreateTaskReq(
      title = s.title.v.trim,
      description = desc,
      statusId = Option(s.statusId.v).filter(_.nonEmpty).map(UUID.fromString),
      sprintId = Option(s.sprint.v).filter(_.nonEmpty).map(UUID.fromString),
      assigneeId = Option(s.assignee.v).filter(_.nonEmpty).map(UUID.fromString),
      parentId = props.parentId,
      startDate = Option(s.start.v).filter(_.nonEmpty),
      dueDate = Option(s.due.v).filter(_.nonEmpty),
      labelIds = s.labels.v.map(UUID.fromString),
      priority = Some(s.priority.v),
      taskType = Some(s.taskType.v),
      fields = s.fields.v.filter((_, v) => !v.isNull && !v.asString.contains("") && !v.asArray.exists(_.isEmpty))
    )
    s.act.run(Api.createTask(props.projectId, r)).onComplete {
      case Success(t) =>
        // テンプレートのサブタスク
        s.template.v.toList.flatMap(_.subtasks).foldLeft(scala.concurrent.Future.successful(())) { (acc, st) =>
          acc.flatMap(_ => Api.createTask(props.projectId, CreateTaskReq(title = st, parentId = Some(t.id), sprintId = r.sprintId,
            assigneeId = r.assigneeId)).map(_ => ()))
        }.failed.foreach(Toasts.error)
        Toasts.show(s"${t.key} を作成しました", Some(s"/tasks/${t.key}"))
        Store.changed()
        if (s.keepOpen.v) { s.title := ""; s.editor.v.foreach(_.clear()) } else close()
      case Failure(e) =>
        s.error := e.getMessage
    }
  }
}

def heading(props: Props): String = if (props.parentId.isDefined) "サブタスクを作成" else "タスクを作成"
def projectName(s: State) = s.meta.mapC(_.map(m => s"${m.project.key} ${m.project.name}").getOrElse(""))
def statusOpts(s: State) = s.meta.mapC(m => Opts.statuses(m.toList.flatMap(_.statuses)))
def sprintOpts(s: State) = s.meta.mapC(_.toList.flatMap(_.sprints).map(sp => Opt(sp.id.toString, sp.name, hint = if (sp.state == "active") "進行中" else "")))
def templateOpts(s: State) = s.templates.mapC(_.map(t => Opt(t.id.toString, t.name,
  hint = (Option.when(t.personal)("自分用").toList ++ Option.when(t.subtasks.nonEmpty)(s"サブタスク ${t.subtasks.size}件")).mkString(" · "))))
def canShare = Store.meta.mapC(_.exists(m => Roles.rank(m.project.role) >= 2))
def isTop(props: Props): Boolean = props.parentId.isEmpty
def statuses(s: State) = s.meta.mapC(_.map(_.statuses).getOrElse(Nil))
def sprints(s: State) = s.meta.mapC(_.map(_.sprints).getOrElse(Nil))
def labels(s: State) = s.meta.mapC(_.map(_.labels).getOrElse(Nil))

/** 項目の並び（プロジェクトの設定のとおり. ヘルプデスクではスプリントを出さない. 畳む項目がなければ区切りも出さない）. */
def order(m: ProjectMetaDto): List[String] = {
  val l = FormLayout.task(m.layout.task, m.fields).filterNot(k => k == "sprint" && m.project.fixedSprint)
  if (l.lastOption.contains(FormLayout.More)) l.init else l
}
def items(s: State) = s.meta.mapC(_.map(order).getOrElse(Nil))

/** 詳細の区切りより後ろ（「▸ 詳細」を開くまで隠す）. */
def folded(s: State, k: String): Boolean = s.meta.v.exists { m =>
  val l = order(m)
  l.contains(FormLayout.More) && l.indexOf(k) > l.indexOf(FormLayout.More)
}

/** 畳んでいる項目の名前（「▸ 詳細（開始日・ラベル）」）. */
def foldedNames(s: State): String = s.meta.v.map { m =>
  val l = order(m)
  l.drop(l.indexOf(FormLayout.More) + 1).map(k => FormLayout.label(k, m.fields, help = false).stripSuffix("（カスタムフィールド）")).mkString("・")
}.getOrElse("")

def fieldOf(s: State, k: String): List[CustomFieldDto] =
  FormLayout.fieldId(k).toList.flatMap(id => s.meta.v.toList.flatMap(_.fields).find(_.id == id))

/** 1 行を使う項目（タイトル・説明・ラベル・区切り・広い入力のフィールド）と、横に並べる項目. */
def itemClass(s: State, k: String): String = {
  val wide = Set("title", "description", "labels", FormLayout.More)(k) ||
    fieldOf(s, k).exists(f => Set(FieldKind.Textarea, FieldKind.Url, FieldKind.Checkbox, FieldKind.Radio)(f.kind))
  if (wide) "field wide" else "field"
}
</script>

<template>
  <form @submit.prevent="submit(s, props)">
    <h2>{{ heading(props) }} <span class="muted small">{{ projectName(s) }}</span></h2>
    <div v-if="s.templates.mapC(_.nonEmpty)" class="field"><span>テンプレート</span>
      <Combo :live="Some(templateOpts(s))" clearLabel="使わない" placeholder="テンプレートを選ぶ（名前で検索）" :onChange="v => applyTemplate(s, v)" />
    </div>
    <div class="items">
      <div v-for="k in items(s)" :key="k" :class='s.more.mapC(m => itemClass(s, k) + (if (folded(s, k) && !m) " gone" else ""))'>
        <template v-if='k == "title"'><span>タイトル</span><input type="text" v-model="s.title" placeholder="何をしますか？" v-focus></template>
        <template v-else-if='k == "type"'><span>種類</span><Combo :bind="Some(s.taskType)" :options="Opts.types" /></template>
        <template v-else-if='k == "priority"'><span>優先度</span><Combo :bind="Some(s.priority)" :options="Opts.priorities" /></template>
        <template v-else-if='k == "status"'><span>ステータス</span><Combo :bind="Some(s.statusId)" :live="Some(statusOpts(s))" /></template>
        <template v-else-if='k == "assignee"'><span>担当者</span><Combo :bind="Some(s.assignee)" :live="Some(s.audience.mapC(Opts.users))" clearLabel="未割り当て" /></template>
        <template v-else-if='k == "sprint"'><span>スプリント</span><Combo :bind="Some(s.sprint)" :live="Some(sprintOpts(s))" clearLabel="バックログ" /></template>
        <template v-else-if='k == "due"'><span>期日</span><input type="date" v-model="s.due"></template>
        <template v-else-if='k == "start"'><span>開始日</span><input type="date" v-model="s.start"></template>
        <template v-else-if='k == "labels"'>
          <span>ラベル</span>
          <div class="chips">
            <label v-for="l in labels(s)" :key="l.id" class="chip"><input type="checkbox" :value="l.id.toString" v-model="s.labels"> {{ l.name }}</label>
            <span v-if="labels(s).mapC(_.isEmpty)" class="muted small">ラベルはありません（タスクの画面で作れます）</span>
          </div>
        </template>
        <template v-else-if='k == "description"'>
          <span>説明</span>
          <RichEditor placeholder="詳しい内容（@でメンション、/でメニュー、画像は貼り付けで添付）" :projectId="Some(props.projectId)"
            :uploadUrl='Some("/api/projects/" + props.projectId + "/uploads")' :onReady="h => s.editor := Some(h)" :onSubmit="_ => submit(s, props)" />
        </template>
        <template v-else-if='k == "more"'>
          <a href="#" class="small" @click.prevent="s.more := !s.more.v">{{ s.more.mapC(m => if (m) "▾ 詳細を閉じる" else "▸ 詳細（" + foldedNames(s) + "）") }}</a>
        </template>
        <template v-else>
          <template v-for="f in fieldOf(s, k)">
            <span>{{ f.name }}{{ if (f.required) " *" else "" }}</span>
            <FieldInput :field="f" :value="None" :live="true" :onChange="v => setField(s, f.id, v)" />
          </template>
        </template>
      </div>
    </div>
    <p v-if="s.error.mapC(_.nonEmpty)" class="error">{{ s.error }}</p>
    <div v-if="s.saving" class="panel tpl-save">
      <label class="field"><span>テンプレートの名前</span><input type="text" v-model="s.tplName" maxlength="100" placeholder="週次レポート"></label>
      <div class="row small">
        <label v-if="canShare"><input type="checkbox" v-model="s.tplShared"> このプロジェクトで共有する（外すと自分用）</label>
        <span class="grow"></span>
        <button type="button" class="small" @click="s.saving := false">やめる</button>
        <button type="button" class="small primary" @click="saveTemplate(s, props)">テンプレートを保存</button>
      </div>
      <p class="muted small">今の入力内容（タイトル・説明・種類・優先度・期日など）を保存します。自分用には、ステータス・担当者・ラベル・カスタムフィールドは入りません。</p>
    </div>
    <div class="actions">
      <label class="small muted"><input type="checkbox" v-model="s.keepOpen"> 続けて作成</label>
      <a v-if="isTop(props)" href="#" class="small" @click.prevent="s.saving := !s.saving.v">テンプレートとして保存</a>
      <span class="grow"></span>
      <button type="button" @click="close()">キャンセル</button>
      <button type="submit" class="primary" :disabled="s.act.busy">作成</button>
    </div>
  </form>
</template>

<style scoped>
.items { display: grid; grid-template-columns: repeat(auto-fill, minmax(140px, 1fr)); gap: 0 .7rem; }
.items .wide { grid-column: 1 / -1; }
/* 畳んだ項目は隠す（v-show は表示のときに display: block を付け、.field の縦並び（flex）を消してしまうので、クラスで隠す） */
.items .gone { display: none; }
.actions { align-items: center; }
.tpl-save { margin-top: .6rem; padding: .6rem .8rem; }
</style>
