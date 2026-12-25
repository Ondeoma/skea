<script lang="scala">
import skea.web.*
import io.circe.Json
import io.circe.syntax.*
import org.scalajs.dom
import skea.shared.*
import skea.web.parts.*

import java.util.UUID
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.util.{Failure, Success}

// タスクの詳細. modal なら、カンバンなどの上にモーダルで出す（閉じると onClose）.
// 変更の同期で詳細を読み直しても、コメント・説明の入力欄は作り直さない（表示中のタスクが変わったときだけ作り直す）.
case class Props(taskKey: String, modal: Boolean = false, onClose: Unit => Unit = _ => ())

/** 表示中のタスク（コメント欄・説明の入力欄はこれが変わったときだけ作り直す）. */
case class Ident(id: UUID, key: String, projectId: UUID, canEdit: Boolean, isAdmin: Boolean)

case class State(detail: RV[Option[TaskDetailDto]] = RV(None),
                 audience: RV[List[UserBrief]] = RV(Nil),
                 requesters: RV[List[UserBrief]] = RV(Nil),
                 error: RV[String] = RV(""),
                 editTitle: RV[Boolean] = RV(false),
                 title: RV[String] = RV(""),
                 editDesc: RV[Boolean] = RV(false),
                 descEditor: RV[Option[EditorHandle]] = RV(None),
                 stale: RV[Boolean] = RV(false),
                 tab: RV[String] = RV("comments"),
                 linkKind: RV[String] = RV(LinkKind.Relates),
                 linkTarget: RV[String] = RV(""),
                 linkTitle: RV[String] = RV(""),
                 addingLink: RV[Boolean] = RV(false),
                 depKey: RV[String] = RV(""),
                 newLabel: RV[String] = RV(""),
                 ident: RV[Option[Ident]] = RV(None),
                 descContent: RV[Option[Json]] = RV(None),
                 rules: RV[List[ManualRuleDto]] = RV(Nil),
                 attView: RV[String] = RV(Prefs.get("task.attView", "tile")),
                 attOpen: RV[Boolean] = RV(Prefs.get("task.attOpen", "true") == "true"),
                 showEmpty: RV[Boolean] = RV(Prefs.get("task.showEmptyFields", "false") == "true"),
                 upload: ActionState)

def initState() = State(upload = useAction())

/** 別のプロジェクトへ移って、キーが変わった. */
def relocated(props: Props, key: String): Unit =
  if (props.modal) props.onClose(()) else Router.replace(s"/tasks/$key" + dom.window.location.hash)

def load(s: State, props: Props): Unit =
  Api.task(props.taskKey).onComplete {
    // 前のキーで開いた（移したタスクのリンク）か、開いている間に別のプロジェクトへ移った
    case Success(d) if d.task.key != props.taskKey.trim.toUpperCase =>
      if (props.modal) Toasts.show(s"${props.taskKey} は ${d.task.key} に移りました", Some(s"/tasks/${d.task.key}"))
      relocated(props, d.task.key)
    case Success(d) =>
      s.detail := Some(d)
      val id = Ident(d.task.id, d.task.key, d.task.projectId, Roles.rank(d.role) >= 2, d.role == Roles.Admin)
      if (!s.ident.v.contains(id)) s.ident := Some(id)
      s.stale := false
      if (!props.modal) pageTitle(s"${d.task.key} ${d.task.title}")
    case Failure(e: ApiError) if e.status == 404 || e.status == 403 => toHelp(s, props, e)
    case Failure(e) => s.error := e.getMessage
  }

/**
 * タスクの画面では開けないが、窓口（問い合わせ側）でなら見られるときは、そちらを開く.
 * 窓口でも見られなければ、元のエラーのまま（タスクがあるかどうかは知らせない）.
 */
def toHelp(s: State, props: Props, e: ApiError): Unit =
  Api.helpTask(props.taskKey).onComplete {
    case Success(d) =>
      val url = "/help/t/" + d.task.key
      if (props.modal) { props.onClose(()); Router.go(url) }
      else Router.replace(url + dom.window.location.hash)
    case Failure(_) => s.error := e.getMessage
  }

/**
 * 選択欄の候補に、今の値の人を足す（候補にいない人〈取り込みで作ったログインできない人・外れたメンバーなど〉でも、
 * 名前を出す. いないと空に見える）.
 */
def withCurrent(us: List[UserBrief], cur: Option[UserBrief]): List[UserBrief] =
  us.distinctBy(_.id) ++ cur.filterNot(c => us.exists(_.id == c.id)).toList

def mounted(s: State, props: Props): Unit = {
  load(s, props)
  Store.openProject(props.taskKey.takeWhile(_ != '-').toUpperCase).foreach { m =>
    Store.audience(m.project.id).foreach(s.audience := _)
    // ヘルプデスクの"ユーザ"も報告者にできる（問い合わせの報告者）
    if (m.project.helpdesk) Api.requesters(m.project.id).foreach(s.requesters := _)
  }
  Api.task(props.taskKey).foreach(d => Api.manualRules(d.task.id).foreach(s.rules := _))
  watch(Store.tick, false)((_, _) => if (s.editDesc.v || s.editTitle.v) s.stale := true else load(s, props))
}

def task(s: State) = s.detail.mapC(_.map(_.task))
def t(s: State): Option[TaskDto] = s.detail.v.map(_.task)

/** 変えるフィールドだけを送る（version で同時更新を検出）. */
def patch(s: State, props: Props, kv: (String, Json)*): Unit = s.detail.v.foreach { d =>
  Api.updateTask(d.task.id, Json.obj((kv :+ ("version" -> d.task.version.asJson))*)).onComplete {
    case Success(_) => load(s, props); Store.changed()
    case Failure(e) => Toasts.error(e); load(s, props)
  }
}

def opt(v: String): Json = if (v.isEmpty) Json.Null else Json.fromString(v)

def saveTitle(s: State, props: Props): Unit = {
  s.editTitle := false
  if (s.title.v.trim.nonEmpty && t(s).exists(_.title != s.title.v.trim)) patch(s, props, "title" -> s.title.v.trim.asJson)
}

def editDesc(s: State): Unit = if (canEdit(s).v) {
  s.descContent := s.detail.v.flatMap(_.description)
  s.editDesc := true
}

def saveDesc(s: State, props: Props): Unit = s.descEditor.v.foreach { ed =>
  s.editDesc := false
  patch(s, props, "description" -> (if (ed.isEmpty()) Json.Null else Editor.fromJs(ed.getJSON())))
}

def toggleLabel(s: State, props: Props, l: LabelDto, on: Boolean): Unit = t(s).foreach { x =>
  val ids = if (on) (x.labelIds :+ l.id).distinct else x.labelIds.filterNot(_ == l.id)
  patch(s, props, "labelIds" -> ids.map(_.toString).asJson)
}

def addLabel(s: State, props: Props): Unit = (Store.meta.v, t(s)) match {
  case (Some(m), Some(x)) if s.newLabel.v.trim.nonEmpty =>
    Toasts.report(Api.post[LabelDto](s"/api/projects/${m.project.id}/labels", LabelReq(s.newLabel.v.trim, None).asJson)) { l =>
      s.newLabel := ""
      Store.reloadMeta()
      patch(s, props, "labelIds" -> (x.labelIds :+ l.id).distinct.map(_.toString).asJson)
    }
  case _ => ()
}

def setField(s: State, props: Props, f: CustomFieldDto, v: Json): Unit = patch(s, props, "fields" -> Json.obj(f.id.toString -> v))
def watchToggle(s: State, props: Props): Unit = s.detail.v.foreach { d =>
  val f = if (d.watching) Api.delete(s"/api/tasks/${d.task.id}/watch") else Api.postUnit(s"/api/tasks/${d.task.id}/watch")
  Toasts.report(f)(_ => load(s, props))
}

def addWatcher(s: State, props: Props, uid: String): Unit = s.detail.v.foreach { d =>
  if (uid.nonEmpty) Toasts.report(Api.addWatcher(d.task.id, UUID.fromString(uid)))(_ => load(s, props))
}

def removeWatcher(s: State, props: Props, u: UserBrief): Unit = s.detail.v.foreach { d =>
  Toasts.report(Api.removeWatcher(d.task.id, u.id))(_ => load(s, props))
}

/** ウォッチャーに追加できる人（プロジェクトのメンバーのうち、まだウォッチしていない人）. */
def watcherCandidates(s: State) = computed {
  val ws = s.detail.v.toList.flatMap(_.watchers.map(_.id)).toSet
  s.audience.v.filterNot(u => ws(u.id))
}

def addLink(s: State, props: Props): Unit = t(s).foreach { x =>
  val target = s.linkTarget.v.trim
  val body =
    if (s.linkKind.v == LinkKind.Web) CreateLinkReq(LinkKind.Web, None, Some(target), Some(s.linkTitle.v.trim).filter(_.nonEmpty))
    else CreateLinkReq(s.linkKind.v, Some(target), None, None)
  Toasts.report(Api.postUnit(s"/api/tasks/${x.id}/links", body.asJson)) { _ =>
    s.linkTarget := ""; s.linkTitle := ""; s.addingLink := false
    load(s, props)
  }
}

def removeLink(s: State, props: Props, l: TaskLinkDto): Unit = t(s).foreach { x =>
  Toasts.report(Api.delete(s"/api/tasks/${x.id}/links/${l.id}"))(_ => load(s, props))
}

def addDep(s: State, props: Props): Unit = t(s).foreach { x =>
  Toasts.report(Api.postUnit(s"/api/tasks/${x.id}/dependencies", CreateDependencyReq(s.depKey.v.trim.toUpperCase, None).asJson)) { _ =>
    s.depKey := ""
    load(s, props)
  }
}

def removeDep(s: State, props: Props, r: TaskRef): Unit = t(s).foreach { x =>
  Toasts.report(Api.delete(s"/api/tasks/${x.id}/dependencies/${r.id}"))(_ => load(s, props))
}

def upload(s: State, props: Props, e: dom.Event): Unit = t(s).foreach { x =>
  val files = Dom.takeFiles(e)
  s.upload.run(files.foldLeft(scala.concurrent.Future.successful(())) { (acc, f) => acc.flatMap(_ => Api.upload(x.id, f).map(_ => ())) }).onComplete { r =>
    r.failed.foreach(Toasts.error)
    load(s, props)
    Store.changed()
  }
}

/** 説明に引用できる添付（説明は"ユーザ"にも見えるので、内部のものは出さない）. */
def descFiles(key: String): Option[() => scala.concurrent.Future[List[AttachmentDto]]] =
  Some(() => Api.task(key).map(_.attachments.filterNot(_.internal)))

def removeAttachment(s: State, props: Props, a: AttachmentDto): Unit =
  Dialog.confirm(s"「${a.fileName}」を削除しますか？", "削除する") { Toasts.report(Api.delete(s"/api/attachments/${a.id}"))(_ => load(s, props)) }

/** 窓口の"ユーザ"に見せるかを切り替える（公開にするときは確かめる）. */
def toggleInternal(s: State, props: Props, a: AttachmentDto): Unit = {
  def run() = Toasts.report(Api.setAttachmentInternal(a.id, !a.internal))(_ => load(s, props))
  if (!a.internal) run()
  else Dialog.confirm(s"「${a.fileName}」を公開しますか？\n問い合わせした\"ユーザ\"に見えるようになります。", "公開する")(run())
}

def runRule(s: State, r: ManualRuleDto): Unit = t(s).foreach { x =>
  Toasts.report(Api.postUnit(s"/api/tasks/${x.id}/automations/${r.id}/run")) { _ =>
    Toasts.show(s"「${r.name}」を実行しました（数秒で反映されます）")
    dom.window.setTimeout(() => Store.changed(), 3000)
  }
}

def deleteTask(s: State, props: Props): Unit = t(s).foreach { x =>
  Dialog.confirm(s"${x.key}「${x.title}」を削除しますか？サブタスクも削除されます。", "削除する") {
    Toasts.report(Api.deleteTask(x.id)) { _ =>
      Toasts.show(s"${x.key} を削除しました")
      Store.changed()
      if (props.modal) props.onClose(()) else Router.go(s"/p/${x.key.takeWhile(_ != '-')}/board")
    }
  }
}

/** 別のプロジェクトへ移す. 移した後は、モーダルなら閉じ、画面なら新しいキーで開き直す. */
def transfer(s: State, props: Props): Unit = t(s).foreach { x =>
  Store.transfer := Some(TransferReq(x, n => relocated(props, n.key)))
}

def addSubtask(s: State): Unit = t(s).foreach(x => Store.createDialog := Some((x.projectId, Some(x.id))))

def copyKey(s: State): Unit = t(s).foreach { x =>
  sbirds.web.Dom.copy(s"${x.key} ${x.title}", "タスクIDとタイトルをコピーしました")
}

def canEdit(s: State) = s.detail.mapC(_.exists(d => Roles.rank(d.role) >= 2))
def isAdmin(s: State) = s.detail.mapC(_.exists(_.role == Roles.Admin))
def statuses = Store.meta.mapC(_.map(_.statuses).getOrElse(Nil))
def sprints = Store.meta.mapC(_.map(_.sprints).getOrElse(Nil))
def sprintOpts = sprints.mapC(_.map(sp => Opt(sp.id.toString, sp.name, hint = if (sp.state == "active") "進行中" else "")))
val linkKinds: List[Opt] = LinkKind.taskKinds.map(k => Opt(k, LinkKind.label(k))) :+ Opt(LinkKind.Web, "Webリンク（URL）")
def labels = Store.meta.mapC(_.map(_.labels).getOrElse(Nil))
def fields = Store.meta.mapC(_.map(_.fields).getOrElse(Nil))

// ---------------------------------------------------------------- カスタムフィールド（説明の下に並べる. 未入力は既定で隠す）

private def blank(v: Option[Json]): Boolean =
  v.forall(j => j.isNull || j.asString.exists(_.trim.isEmpty) || j.asArray.exists(_.isEmpty))
def emptyCount(s: State) = computed { s.detail.v.fold(0)(d => fields.v.count(f => blank(d.fields.get(f.id.toString)))) }
def shownFields(s: State) = computed {
  s.detail.v.fold(List.empty[CustomFieldDto])(d => fields.v.filter(f => s.showEmpty.v || !blank(d.fields.get(f.id.toString))))
}
/** 未入力のフィールドを出すかは、この端末で覚えておく. */
def setShowEmpty(s: State, on: Boolean): Unit = { s.showEmpty := on; Prefs.set("task.showEmptyFields", on.toString) }
/** 複数行の文字・選択肢の多いものは、横いっぱいに使う. */
def fieldClass(f: CustomFieldDto): String =
  if (f.kind == "textarea" || ((f.kind == "radio" || f.kind == "checkbox") && f.options.size > 4)) "field cf wide" else "field cf"
def statusOf(s: State) = computed { s.detail.v.flatMap(d => Store.meta.v.flatMap(_.statuses.find(_.id == d.task.statusId))) }
def overdue(s: State) = computed { s.detail.v.exists(d => Fmt.isOverdue(d.task.dueDate, statusOf(s).v.exists(_.category == StatusCategory.Done))) }
/** 添付ファイルの見せ方（tile / list）と開閉は、この端末で覚えておく. */
def setAttView(s: State, v: String): Unit = { s.attView := v; Prefs.set("task.attView", v) }
def toggleAtt(s: State): Unit = { s.attOpen := !s.attOpen.v; Prefs.set("task.attOpen", s.attOpen.v.toString) }
def attViewClass(s: State, v: String) = s.attView.mapC(x => if (x == v) "ghost small active" else "ghost small")
def isImage(a: AttachmentDto): Boolean = a.contentType.startsWith("image/")

def tabClass(s: State, name: String) = s.tab.mapC(x => if (x == name) "active" else "")
def projectLink(s: State) = s.detail.mapC(_.map(d => "/p/" + d.task.key.takeWhile(_ != '-') + "/board").getOrElse("/"))
def isWeb(s: State) = s.linkKind.mapC(_ == LinkKind.Web)
def spent(s: State) = s.detail.mapC(_.map(d => Minutes.format(d.task.spentMinutes)).getOrElse(""))
def descHtml(s: State) = s.detail.mapC(_.map(_.descriptionHtml).getOrElse(""))
def noDesc(s: State) = computed { !s.editDesc.v && s.detail.v.exists(_.descriptionHtml.isEmpty) }
def pageClass(props: Props): String = if (props.modal) "tv in-modal" else "page tv"
def catOf(id: UUID): String = Fmt.statusCat(Store.meta.v, id)
def nameOf(id: UUID): String = Fmt.statusName(Store.meta.v, id)

</script>

<template>
  <div :class="pageClass(props)">
    <p v-if="s.error.mapC(_.nonEmpty)" class="error">{{ s.error }}</p>
    <template v-for="d in s.detail.mapC(_.toList)">
      <div class="crumbs small row">
        <RouterLink :to="projectLink(s).v">{{ d.task.key.takeWhile(_ != '-') }}</RouterLink>
        <template v-for="a in d.ancestors"> / <RouterLink :to='"/tasks/" + a.key'>{{ a.key }}</RouterLink></template>
        / <a href="#" class="key" @click.prevent="copyKey(s)" title="コピー">{{ d.task.key }}</a>
        <span class="grow"></span>
        <a v-if="props.modal" :href='"/tasks/" + d.task.key' target="_blank" rel="noopener" class="small">↗ 画面で開く</a>
        <button v-if="props.modal" class="ghost small" @click="props.onClose(())" title="閉じる（Esc）">✕</button>
      </div>
      <div v-if="s.stale" class="stale small">ほかの人がこのタスクを更新しました。<a href="#" @click.prevent="load(s, props)">最新の内容を読み込む</a></div>
    </template>
    <div v-if="s.ident.mapC(_.isDefined)" class="layout">
      <div class="main">
        <template v-for="d in s.detail.mapC(_.toList)">
          <h1 v-if="s.editTitle.mapC(!_)" class="title" @click="if (canEdit(s).v) { s.title := d.task.title; s.editTitle := true }">{{ d.task.title }}</h1>
          <form v-if="s.editTitle" @submit.prevent="saveTitle(s, props)" class="row">
            <input type="text" v-model="s.title" class="grow title-input" v-focus @keydown.esc="s.editTitle := false">
            <button type="submit" class="primary small">保存</button><button type="button" class="small" @click="s.editTitle := false">キャンセル</button>
          </form>
          <div class="toolbar row">
            <button v-if="canEdit(s)" class="small" @click="addSubtask(s)">＋ サブタスク</button>
            <button v-if="canEdit(s)" class="small" @click="s.addingLink := !s.addingLink.v">🔗 リンク</button>
            <label v-if="canEdit(s)" class="btn small">📎 添付<input type="file" multiple class="hidden" @change="upload(s, props, event)"></label>
            <RouterLink v-if="Store.helpdesk" :to='"/help/t/" + d.task.key' class="btn small">🙋 窓口の画面へ</RouterLink>
            <span v-if="s.upload.busy" class="muted small">アップロード中…</span>
          </div>
        </template>

        <section v-for="i in s.ident.mapC(_.toList)">
          <h3>説明 <button v-if="computed { canEdit(s).v && !s.editDesc.v }" class="small" title="説明を編集する（本文のダブルクリックでも編集できます）" @click="editDesc(s)">✎ 編集</button></h3>
          <div v-if="s.editDesc.mapC(!_)" class="rich desc" v-html="descHtml(s)" v-rich="descHtml(s)" @dblclick="editDesc(s)"></div>
          <p v-if="noDesc(s)" class="muted small">説明はありません</p>
          <div v-if="s.editDesc">
            <RichEditor :content="s.descContent.v" :projectId="Some(i.projectId)" :taskId="Some(i.id)" :files="descFiles(i.key)" :autofocus="true"
              placeholder="詳しい内容（@でメンション、/でメニュー、画像は貼り付けで添付）" :onReady="h => s.descEditor := Some(h)" :onSubmit="_ => saveDesc(s, props)" />
            <div class="row actions"><button class="primary small" @click="saveDesc(s, props)">保存</button><button class="small" @click="s.editDesc := false">キャンセル</button></div>
          </div>
        </section>

        <template v-for="d in s.detail.mapC(_.toList)">

          <section v-if="fields.mapC(_.nonEmpty)" class="cfs">
            <div class="row cf-head">
              <h3>フィールド</h3>
              <span class="grow"></span>
              <label v-if="emptyCount(s).mapC(_ > 0)" class="small muted check">
                <input type="checkbox" :checked="s.showEmpty" @change="setShowEmpty(s, event.checked)"> 未入力のフィールドも表示（{{ emptyCount(s) }}）
              </label>
            </div>
            <div v-if="shownFields(s).mapC(_.nonEmpty)" class="cf-grid">
              <div v-for="f in shownFields(s)" :key="f.id" :class="fieldClass(f)">
                <span>{{ f.name }}<b v-if="f.required" class="req" title="必須"> *</b></span>
                <FieldInput :field="f" :value="d.fields.get(f.id.toString)" :disabled="!canEdit(s).v" :onChange="v => setField(s, props, f, v)" />
              </div>
            </div>
            <p v-else class="muted small">入力済みのフィールドはありません</p>
          </section>

          <section v-if="d.subtasks.nonEmpty">
            <h3>サブタスク <span class="muted small">{{ d.task.doneSubtaskCount }}/{{ d.task.subtaskCount }}</span></h3>
            <div class="table-wrap">
              <table class="list"><tbody>
                <tr v-for="c in d.subtasks" :key="c.id" class="clickable" @click='Router.go("/tasks/" + c.key)'>
                  <td class="key">{{ c.key }}</td><td>{{ c.title }}</td>
                  <td><span :class='"badge cat-" + catOf(c.statusId)'>{{ nameOf(c.statusId) }}</span></td>
                  <td><Avatar :user="c.assignee.map(person)" :size="20" /></td>
                </tr>
              </tbody></table>
            </div>
          </section>

          <section v-if="computed { d.links.nonEmpty || s.addingLink.v }">
            <h3>リンク</h3>
            <div v-for="l in d.links" :key="l.id" class="link-row">
              <span class="muted small kind">{{ LinkKind.label(l.kind) }}</span>
              <template v-if="l.target.isDefined">
                <RouterLink :to='"/tasks/" + l.target.get.key' class="key">{{ l.target.get.key }}</RouterLink>
                <span class="grow">{{ l.target.get.title }}</span>
                <span :class='"badge cat-" + l.target.get.statusCategory'>{{ l.target.get.statusName }}</span>
              </template>
              <template v-else><a :href='Fmt.href(l.url.getOrElse(""))' target="_blank" rel="noopener" class="grow" v-rich="l.url">{{ l.title }}</a></template>
              <button v-if="canEdit(s)" class="ghost small" @click="removeLink(s, props, l)">×</button>
            </div>
            <form v-if="s.addingLink" class="row addlink" @submit.prevent="addLink(s, props)">
              <Combo :bind="Some(s.linkKind)" :options="linkKinds" />
              <input type="text" v-model="s.linkTarget" :placeholder='if (isWeb(s).v) "https://..." else "タスクID（例: DEMO-3）"' class="grow">
              <input v-if="isWeb(s)" type="text" v-model="s.linkTitle" placeholder="表示名（任意）">
              <button type="submit" class="primary small">追加</button>
            </form>
          </section>

          <section v-if="d.attachments.nonEmpty">
            <div class="row att-head">
              <h3 class="grow"><button class="fold" :aria-expanded="s.attOpen.v.toString" @click="toggleAtt(s)">{{ if (s.attOpen.v) "▾" else "▸" }} 添付ファイル <span class="muted small">（{{ d.attachments.size }}）</span></button></h3>
              <template v-if="s.attOpen">
                <button :class='attViewClass(s, "tile")' title="タイルで表示" @click='setAttView(s, "tile")'>▦</button>
                <button :class='attViewClass(s, "list")' title="リストで表示" @click='setAttView(s, "list")'>☰</button>
              </template>
            </div>
            <template v-if="s.attOpen">
              <div v-if='computed { s.attView.v == "list" }' class="att-list">
                <div v-for="a in d.attachments" :key="a.id" class="att-row">
                  <a :href="a.url" target="_blank" rel="noopener" class="thumb">
                    <img v-if="isImage(a)" :src="a.url" alt="" loading="lazy">
                    <span v-else>📄</span>
                  </a>
                  <a :href="a.url" target="_blank" rel="noopener" class="grow ell small">{{ a.fileName }}</a>
                  <span v-if="a.internal" class="small" title="内部の添付（問い合わせした&quot;ユーザ&quot;には見えません）">🔒</span>
                  <span class="muted small">{{ Formats.bytes(a.size) }}</span>
                  <button v-if="computed { canEdit(s).v && Store.helpdesk.v }" class="ghost small" @click="toggleInternal(s, props, a)">{{ if (a.internal) "公開にする" else "内部にする" }}</button>
                  <button v-if="canEdit(s)" class="ghost small" @click="removeAttachment(s, props, a)">削除</button>
                </div>
              </div>
              <div v-else class="atts">
                <div v-for="a in d.attachments" :key="a.id" class="att">
                  <a :href="a.url" target="_blank" rel="noopener">
                    <img v-if="isImage(a)" :src="a.url" alt="" loading="lazy">
                    <span v-else class="file-icon">📄</span>
                  </a>
                  <div class="small att-name"><span v-if="a.internal" title="内部の添付（問い合わせした&quot;ユーザ&quot;には見えません）">🔒 </span><a :href="a.url" target="_blank" rel="noopener">{{ a.fileName }}</a></div>
                  <div class="muted small">{{ Formats.bytes(a.size) }} <button v-if="computed { canEdit(s).v && Store.helpdesk.v }" class="ghost small" @click="toggleInternal(s, props, a)">{{ if (a.internal) "公開にする" else "内部にする" }}</button>
                  <button v-if="canEdit(s)" class="ghost small" @click="removeAttachment(s, props, a)">削除</button></div>
                </div>
              </div>
            </template>
          </section>

        </template>

        <template v-for="i in s.ident.mapC(_.toList)">
          <nav class="tabs">
            <button :class='tabClass(s, "comments")' @click='s.tab := "comments"'>コメント</button>
            <button :class='tabClass(s, "worklogs")' @click='s.tab := "worklogs"'>作業時間</button>
            <button :class='tabClass(s, "history")' @click='s.tab := "history"'>履歴</button>
          </nav>
          <Comments v-if='s.tab.mapC(_ == "comments")' :taskId="i.id" :taskKey="i.key" :projectId="i.projectId" :canEdit="i.canEdit" :isAdmin="i.isAdmin" />
          <WorkPanel v-if='s.tab.mapC(_ == "worklogs")' :taskId="i.id" :canEdit="i.canEdit" tab="worklogs" :onChanged="_ => load(s, props)" />
          <WorkPanel v-if='s.tab.mapC(_ == "history")' :taskId="i.id" :canEdit="false" tab="history" />
        </template>
      </div>

      <aside class="side">
        <!-- ヘルプデスク: 問い合わせする"ユーザ"への共有（詳細を読み直しても作り直さない） -->
        <template v-for="i in s.ident.mapC(_.toList)">
          <div v-if="Store.helpdesk" class="grp">
            <SharePanel :taskId="i.id" :projectId="i.projectId" :canEdit="i.canEdit" :onChanged="_ => load(s, props)" />
          </div>
        </template>
        <template v-for="d in s.detail.mapC(_.toList)">
          <div class="grp">
            <h4 class="grp-title">ステータス</h4>
            <div :class='"field status cat-" + catOf(d.task.statusId)'>
              <Combo :options="Opts.statuses(statuses.v)" :value="d.task.statusId.toString" :disabled="!canEdit(s).v"
                :onChange='v => patch(s, props, "statusId" -> Json.fromString(v))' />
            </div>
            <DevPanel :branches="d.branches" :commits="d.commits" :pulls="d.pulls" />
          </div>
          <div class="grp">
            <h4 class="grp-title">詳細</h4>
            <div class="two">
              <div class="field"><span>種類</span>
                <Combo :options="Opts.types" :value="d.task.taskType" :disabled="!canEdit(s).v" :onChange='v => patch(s, props, "taskType" -> Json.fromString(v))' />
              </div>
              <div class="field"><span>優先度</span>
                <Combo :options="Opts.priorities" :value="d.task.priority" :disabled="!canEdit(s).v" :onChange='v => patch(s, props, "priority" -> Json.fromString(v))' />
              </div>
            </div>
            <div class="field"><span>担当者</span>
              <Combo :options="Opts.users(withCurrent(s.audience.v, d.task.assignee))" :value='d.task.assignee.map(_.id.toString).getOrElse("")' clearLabel="未割り当て"
                :disabled="!canEdit(s).v" :onChange='v => patch(s, props, "assigneeId" -> opt(v))' />
            </div>
            <div class="field"><span>報告者</span>
              <Combo :options="Opts.users(withCurrent(s.audience.v ++ s.requesters.v, d.task.reporter))" :value='d.task.reporter.map(_.id.toString).getOrElse("")' clearLabel="なし"
                :disabled="!canEdit(s).v" :onChange='v => patch(s, props, "reporterId" -> opt(v))' />
            </div>
          </div>
          <div class="grp">
            <h4 class="grp-title">予定・実績</h4>
            <div v-if="Store.fixedSprint.mapC(!_)" class="field"><span>スプリント</span>
              <Combo :options="sprintOpts.v" :value='d.task.sprintId.map(_.toString).getOrElse("")' clearLabel="バックログ"
                :disabled="!canEdit(s).v" :onChange='v => patch(s, props, "sprintId" -> opt(v))' />
            </div>
            <div class="dates">
              <label class="field"><span>開始日</span>
                <input type="date" :value='d.task.startDate.getOrElse("")' :disabled="canEdit(s).mapC(!_)" @change='patch(s, props, "startDate" -> opt(event.value))'>
              </label>
              <label class="field"><span>期日</span>
                <input type="date" :class='overdue(s).mapC(o => if (o) "overdue" else "")' :value='d.task.dueDate.getOrElse("")' :disabled="canEdit(s).mapC(!_)"
                  @change='patch(s, props, "dueDate" -> opt(event.value))'>
              </label>
            </div>
            <div class="field"><span>作業時間</span>
              <div class="small">{{ spent(s) }}</div>
            </div>
          </div>
          <div class="grp">
            <h4 class="grp-title">ラベル・関連</h4>
            <div class="field"><span>ラベル</span>
              <div class="chips">
                <label v-for="l in labels" :key="l.id" class="lab">
                  <input type="checkbox" :checked="d.task.labelIds.contains(l.id)" :disabled="canEdit(s).mapC(!_)" @change="toggleLabel(s, props, l, event.checked)">
                  <span class="label-chip" :style='"background:" + l.color'>{{ l.name }}</span>
                </label>
              </div>
              <form v-if="canEdit(s)" class="row" @submit.prevent="addLabel(s, props)"><input type="text" v-model="s.newLabel" placeholder="新しいラベル" class="grow small"></form>
            </div>
            <div class="field"><span>先行タスク（ガント）</span>
              <div v-for="p in d.predecessors" :key="p.id" class="row small">
                <RouterLink :to='"/tasks/" + p.key' class="key">{{ p.key }}</RouterLink><span class="grow ell">{{ p.title }}</span>
                <button v-if="canEdit(s)" class="ghost small" @click="removeDep(s, props, p)">×</button>
              </div>
              <form v-if="canEdit(s)" class="row" @submit.prevent="addDep(s, props)"><input type="text" v-model="s.depKey" placeholder="タスクID" class="grow small"></form>
              <div v-for="p in d.successors" :key="p.id" class="small muted">後続: <RouterLink :to='"/tasks/" + p.key'>{{ p.key }}</RouterLink> {{ p.title }}</div>
            </div>
          </div>
          <div class="grp">
            <h4 class="grp-title">ウォッチャー <span class="count">{{ d.watchers.size }}</span></h4>
            <div class="field">
              <div v-for="w in d.watchers" :key="w.id" class="row small watcher">
                <Avatar :user="Some(person(w))" :size="20" /><span class="grow ell">{{ w.name }}</span>
                <button v-if="canEdit(s)" class="ghost small" @click="removeWatcher(s, props, w)" title="ウォッチャーから外す">×</button>
              </div>
              <Combo v-if="canEdit(s)" :options="Opts.users(watcherCandidates(s).v)" :small="true" :keep="false"
                placeholder="＋ ウォッチャーを追加（名前で検索）" :onChange="v => addWatcher(s, props, v)" />
              <button class="small" @click="watchToggle(s, props)">{{ if (d.watching) "👁 自分のウォッチをやめる" else "👁 自分もウォッチする" }}</button>
            </div>
          </div>
          <div v-if="computed { s.rules.v.nonEmpty && canEdit(s).v }" class="grp field"><h4 class="grp-title">自動化</h4>
            <button v-for="r in s.rules" :key="r.id" class="small" @click="runRule(s, r)">⚡ {{ r.name }}</button>
          </div>
          <div class="grp">
            <div class="muted small meta">
              作成 <span :title="Fmt.dateTime(d.task.createdAt)">{{ Fmt.at(d.task.createdAt) }}</span><br>更新 <span :title="Fmt.dateTime(d.task.updatedAt)">{{ Fmt.at(d.task.updatedAt) }}</span>
              <template v-if="d.task.resolvedAt.isDefined"><br>完了 {{ d.task.resolvedAt.map(Fmt.dateTime).getOrElse("") }}</template>
            </div>
            <button v-if="canEdit(s)" class="small transfer" @click="transfer(s, props)">別のプロジェクトに移動</button>
            <button v-if="canEdit(s)" class="danger small" @click="deleteTask(s, props)">タスクを削除</button>
          </div>
        </template>
      </aside>
    </div>
    <template v-for="i in s.ident.mapC(_.toList)">
    </template>
  </div>
</template>

<style scoped>
.crumbs { margin-bottom: .4rem; color: var(--muted); }
.stale { background: rgba(217, 119, 6, .14); border-radius: 8px; padding: .5rem .8rem; margin-bottom: .6rem; }
.layout { display: grid; grid-template-columns: minmax(0, 1fr) 290px; gap: 2rem; align-items: start; }
@media (max-width: 900px) { .layout { grid-template-columns: minmax(0, 1fr); } }
.title { cursor: text; margin-bottom: .6rem; word-break: break-word; }
.title-input { font-size: 1.2rem; font-weight: 600; }
.toolbar { margin-bottom: .6rem; }
section { margin-bottom: 1.2rem; }
.desc { padding: .2rem 0; }
.actions { margin-top: .4rem; }
.link-row, .commit { display: flex; gap: .6rem; align-items: center; padding: .35rem 0; border-bottom: 1px solid var(--line); }
.kind { width: 8em; flex: none; }
.addlink { margin-top: .5rem; }
.atts { display: grid; grid-template-columns: repeat(auto-fill, minmax(140px, 1fr)); gap: .6rem; }
.att { border: 1px solid var(--line); border-radius: 8px; padding: .4rem; }
.att img { width: 100%; height: 90px; object-fit: cover; border-radius: 5px; display: block; }
.file-icon { display: flex; height: 90px; align-items: center; justify-content: center; font-size: 2rem; }
.att-name { word-break: break-all; margin-top: .2rem; }
.att-head { align-items: center; gap: .3rem; margin-bottom: .4rem; }
.att-head h3 { margin: 0; }
.fold { all: unset; cursor: pointer; font: inherit; }
.fold:focus-visible { outline: 2px solid var(--accent); border-radius: 4px; }
.att-head .active { background: var(--line); }
.att-list { border-top: 1px solid var(--line); }
.att-row { display: flex; gap: .6rem; align-items: center; padding: .25rem 0; border-bottom: 1px solid var(--line); }
.att-row .thumb { flex: none; width: 32px; height: 32px; display: flex; align-items: center; justify-content: center; }
.att-row .thumb img { width: 32px; height: 32px; object-fit: cover; border-radius: 4px; display: block; }
.side { background: var(--side); border: 1px solid var(--line); border-radius: 10px; position: sticky; top: calc(var(--header) + 1rem); }
/* 右の欄は、まとまりごとに線で区切り、見出しを付ける */
.grp { padding: .85rem 1rem; }
.grp + .grp { border-top: 1px solid var(--line); }
.grp > .field:last-child, .grp.field { margin-bottom: 0; }
.count { margin-left: .2rem; padding: 0 .45rem; border-radius: 999px; background: var(--hover); color: var(--muted); font-size: .72rem; font-weight: 600; }
/* ステータスは、区分の色の帯で目立たせる */
.status { --cat: var(--muted); border-left: 4px solid var(--cat); border-radius: 8px; background: color-mix(in srgb, var(--cat) 14%, transparent); padding: .35rem .35rem .35rem .45rem; font-weight: 600; }
.status.cat-in_progress { --cat: var(--accent); }
.status.cat-waiting { --cat: var(--warn); }
.status.cat-done { --cat: var(--ok); }
@media (max-width: 900px) { .side { position: static; } }
.side select, .side input[type="text"], .side input[type="date"], .side textarea { width: 100%; min-width: 0; }
.side .field { min-width: 0; }
.two { display: grid; grid-template-columns: 1fr 1fr; gap: 0 .5rem; }
.two .combo { min-width: 0; }
.dates { display: grid; grid-template-columns: repeat(auto-fit, minmax(118px, 1fr)); gap: 0 .5rem; }
.cf-head { align-items: center; margin-bottom: .3rem; }
.cf-head h3 { margin: 0; }
.check { display: inline-flex; align-items: center; gap: .3rem; cursor: pointer; white-space: nowrap; }
.cf-grid { display: grid; grid-template-columns: repeat(auto-fill, minmax(min(100%, 15rem), 1fr)); gap: .2rem 1rem;
  padding: .7rem .9rem; border: 1px solid var(--line); border-radius: 10px; background: var(--side); }
.cf { min-width: 0; margin: 0; }
.cf.wide { grid-column: 1 / -1; }
.cf input[type="text"], .cf input[type="url"], .cf input[type="datetime-local"], .cf textarea { width: 100%; min-width: 0; }
.cf .combo { min-width: 0; width: 100%; }
.req { color: var(--danger, #d33); font-weight: 600; }
.watcher { padding: .1rem 0; flex-wrap: nowrap; }
.tv.in-modal .layout { grid-template-columns: minmax(0, 1fr) 260px; gap: 1.2rem; }
.tv.in-modal .side { position: static; }
@media (max-width: 900px) { .tv.in-modal .layout { grid-template-columns: minmax(0, 1fr); } }
.lab { display: inline-flex; align-items: center; gap: .2rem; }
.ell { overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.meta { margin: 0 0 .7rem; }
.transfer { margin-right: .4rem; }
.status-sel.cat-done { color: var(--ok); } .status-sel.cat-in_progress { color: var(--accent); } .status-sel.cat-waiting { color: var(--warn); }
</style>
