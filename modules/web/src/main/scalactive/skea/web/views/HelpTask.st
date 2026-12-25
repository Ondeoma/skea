<script lang="scala">
import skea.web.*
import skea.web.parts.*
import io.circe.syntax.*
import org.scalajs.dom
import skea.shared.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.util.{Failure, Success}

// ヘルプデスクの問い合わせ（/help/t/KEY）: 内容・ステータス・やりとり（公開のコメントだけ）・返信・添付.
// エージェントの内部メモ・作業時間・ラベルなどは出さない（API も返さない）.
// 詳細を読み直しても、返信・件名と本文の編集・共有の入力欄は作り直さない（書きかけが消えないように、詳細の v-for の外に置く）.
case class Props(taskKey: String)

/** 表示中の問い合わせ（入力欄はこれが変わったときだけ作り直す）. */
case class Ident(id: java.util.UUID, projectId: java.util.UUID)

case class State(detail: RV[Option[HelpTaskDetailDto]] = RV(None),
                 ident: RV[Option[Ident]] = RV(None),
                 error: RV[String] = RV(""),
                 editor: RV[Option[EditorHandle]] = RV(None),
                 // 件名・本文の編集（起票した本人で、プロジェクトの設定で許しているとき）
                 editing: RV[Boolean] = RV(false),
                 editTitle: RV[String] = RV(""),
                 // 本文を変えたか（件名だけを直したときに、本文を送り直さない）
                 descChanged: RV[Boolean] = RV(false),
                 descContent: RV[Option[io.circe.Json]] = RV(None),
                 descEditor: RV[Option[EditorHandle]] = RV(None),
                 // 編集中のコメント（自分のもので、プロジェクトの設定で許しているとき）
                 editingComment: RV[Option[java.util.UUID]] = RV(None),
                 act: ActionState,
                 upload: ActionState,
                 shares: RV[Option[HelpSharesDto]] = RV(None))

def initState() = State(act = useAction(), upload = useAction())

/** 詳細を読む. first（画面を開いたとき）なら、URL の #comment-… まで動く. */
def load(s: State, props: Props, first: Boolean = false): Unit =
  Api.helpTask(props.taskKey).onComplete {
    case Success(d) =>
      // 編集中のコメントは前のまま残す（値が変わると、編集欄が作り直されて書きかけが消える）
      val editing = comments(s).v.filter(c => s.editingComment.v.contains(c.id))
      s.detail := Some(d.copy(comments = d.comments.map(c => editing.find(_.id == c.id).getOrElse(c))))
      val i = Ident(d.task.id, d.task.projectId)
      if (!s.ident.v.contains(i)) s.ident := Some(i)
      pageTitle(s"${d.task.key} ${d.task.title}")
      val h = dom.window.location.hash
      if (first && h.startsWith("#comment-")) dom.window.setTimeout(() => Option(dom.document.getElementById(h.drop(1))).foreach(_.scrollIntoView(true)), 150)
    case Failure(e) => s.error := e.getMessage
  }

def startEdit(s: State, d: HelpTaskDetailDto): Unit = {
  s.editTitle := d.task.title
  s.descContent := d.description.map(Help.forEdit)
  s.descChanged := false
  s.editing := true
}

def saveEdit(s: State, props: Props): Unit = s.descEditor.v.foreach { ed =>
  val title = s.editTitle.v.trim
  if (title.isEmpty) Toasts.show("件名を入力してください", error = true)
  else if (!s.act.busy.v) {
    val desc = Option.when(s.descChanged.v)("description" -> (if (ed.isEmpty()) io.circe.Json.Null else Editor.fromJs(ed.getJSON())))
    val body = io.circe.Json.fromFields(("title" -> title.asJson) :: desc.toList)
    Toasts.report(s.act.run(Api.patchUnit(s"/api/help/tasks/${Api.enc(props.taskKey)}", body))) { _ =>
      s.editing := false
      Toasts.show("保存しました")
      load(s, props)
    }
  }
}

/** 起票した本人が完了にする・再開する（プロジェクトの設定で許しているとき）. */
def isDone(d: HelpTaskDetailDto): Boolean = d.task.statusCategory == StatusCategory.Done
def setDone(s: State, props: Props, done: Boolean): Unit = {
  val (path, msg, ok) =
    if (done) ("close", "この問い合わせを完了にしますか？（あとで再開できます）", "完了にする")
    else ("reopen", "この問い合わせを再開しますか？（担当者に知らせます）", "再開する")
  Dialog.confirm(msg, ok) {
    Toasts.report(Api.postUnit(s"/api/help/tasks/${Api.enc(props.taskKey)}/$path")) { _ =>
      Toasts.show(if (done) "完了にしました" else "再開しました")
      load(s, props)
    }
  }
}

/** 起票した本人が削除する（プロジェクトの設定で許しているとき）. 消したら窓口の一覧に戻る. */
def remove(s: State, props: Props, d: HelpTaskDetailDto): Unit =
  Dialog.confirm(s"問い合わせ「${d.task.title}」を削除しますか？（コメント・添付もあわせて消え、元に戻せません）", "削除する") {
    Toasts.report(Api.delete(s"/api/help/tasks/${Api.enc(props.taskKey)}")) { _ =>
      Toasts.show("問い合わせを削除しました")
      Router.go("/help/" + d.projectKey)
    }
  }

def loadShares(s: State, props: Props): Unit =
  Api.get[HelpSharesDto](s"/api/help/tasks/${Api.enc(props.taskKey)}/shares").foreach(x => s.shares := Some(x))

/** 自分の共有をこの一覧にする（エージェントが共有したものは残る）. */
def saveShares(s: State, props: Props, ids: List[java.util.UUID], msg: String, userIds: Option[List[java.util.UUID]] = None): Unit =
  Toasts.report(Api.put[HelpSharesDto](s"/api/help/tasks/${Api.enc(props.taskKey)}/shares", HelpSharesReq(ids, userIds).asJson)) { x =>
    s.shares := Some(x)
    Toasts.show(msg)
    load(s, props)
  }

def mineIds(s: State): List[java.util.UUID] = s.shares.v.toList.flatMap(_.current.filter(_.removable).map(_.groupId))
def mineUserIds(s: State): List[java.util.UUID] = s.shares.v.toList.flatMap(_.users.filter(_.removable).map(_.userId))

/** 共有先を足す（"g:" はグループ、"u:" は人）. */
def addShare(s: State, props: Props, v: String): Unit = {
  val msg = "共有しました（相手に通知し、ウォッチャーにも登録しました）"
  if (v.startsWith("g:")) saveShares(s, props, (mineIds(s) :+ java.util.UUID.fromString(v.drop(2))).distinct, msg)
  else if (v.startsWith("u:")) saveShares(s, props, mineIds(s), msg, Some((mineUserIds(s) :+ java.util.UUID.fromString(v.drop(2))).distinct))
}

def removeShare(s: State, props: Props, id: java.util.UUID): Unit =
  saveShares(s, props, mineIds(s).filterNot(_ == id), "共有をやめました")

def removeShareUser(s: State, props: Props, id: java.util.UUID): Unit =
  saveShares(s, props, mineIds(s), "共有をやめました", Some(mineUserIds(s).filterNot(_ == id)))

def shareOpts(s: State) = s.shares.mapC(_.toList.flatMap(x =>
  x.options.map(o => Opt("g:" + o.groupId, o.name, icon = "👥")) ++ x.userOptions.map(u => Opt("u:" + u.userId, u.name, icon = "👤"))))
def canShare(s: State) = s.shares.mapC(_.exists(_.canShare))
def showShares(s: State) = s.shares.mapC(_.exists(x => x.canShare || x.current.nonEmpty || x.users.nonEmpty))

def mounted(s: State, props: Props): Unit = {
  load(s, props, first = true)
  loadShares(s, props)
  watch(Store.helpTick, false)((_, _) => load(s, props))
}

def reply(s: State, props: Props): Unit = s.editor.v.foreach { ed =>
  if (!ed.isEmpty() && !s.act.busy.v)
    Toasts.report(s.act.run(Api.helpReply(props.taskKey, Editor.fromJs(ed.getJSON())))) { c =>
      ed.clear()
      s.detail := s.detail.v.map(d => d.copy(comments = d.comments :+ c))
      load(s, props) // 返信に付けたファイルを、添付の一覧に出す
    }
}

/** ファイルを返信欄に入れる（一時置き場に置き、返信したときに問い合わせの添付になる）. */
def upload(s: State, props: Props, e: dom.Event): Unit = s.editor.v.foreach { ed =>
  s.upload.run(ed.upload(Dom.takeFiles(e))).onComplete(
    _.fold(Toasts.error, n => if (n > 0) Toasts.show(s"$n 件のファイルを返信欄に入れました（返信すると添付されます）")))
}

/** 件名・本文の編集に貼るファイル（すぐに問い合わせの添付になる）. */
def descUploadUrl(i: Ident): Option[String] = Some(s"/api/help/tasks/${i.id}/attachments")
/** 返信に付けるファイル（返信するまでは一時置き場）. */
def replyUploadUrl(i: Ident): Option[String] = Some(s"/api/help/projects/${i.projectId}/uploads")

def watchToggle(s: State, props: Props): Unit = s.detail.v.foreach { d =>
  val url = s"/api/help/tasks/${d.task.key}/watch"
  Toasts.report(if (d.watching) Api.delete(url) else Api.postUnit(url))(_ => load(s, props))
}

def watchLabel(s: State) = s.detail.mapC(d => if (d.exists(_.watching)) "🔔 通知を受け取っています" else "🔕 通知を受け取る")

/** やりとり. 詳細を読み直しても、編集中のコメントの入力欄を作り直さないように、詳細の v-for の外で出す. */
def comments(s: State) = s.detail.mapC(_.toList.flatMap(_.comments))
def updateComments(s: State, f: List[CommentDto] => List[CommentDto]): Unit =
  s.detail := s.detail.v.map(d => d.copy(comments = f(d.comments)))
def changed(s: State, c: CommentDto): Unit = updateComments(s, _.map(x => if (x.id == c.id) c else x))
</script>

<template>
  <div class="page narrow help">
    <p v-if="s.error.mapC(_.nonEmpty)" class="error">{{ s.error }}</p>
    <template v-for="d in s.detail.mapC(_.toList)">
      <p class="small"><RouterLink :to='"/help/" + d.projectKey'>← {{ d.projectName }}</RouterLink></p>
      <div class="row top">
        <span class="badge" :style="HelpGroups.statusStyle(d.task)">{{ d.task.statusName }}</span>
        <h1 class="grow">{{ d.task.title }}</h1>
        <button v-if="d.canClose && !isDone(d)" class="small" @click="setDone(s, props, true)">✓ 完了にする</button>
        <button v-if="d.canClose && isDone(d)" class="small" @click="setDone(s, props, false)">↺ 再開する</button>
        <button v-if="d.canDelete" class="danger small" @click="remove(s, props, d)">削除</button>
      </div>
      <p class="muted small">
        {{ d.task.key }} ・ {{ d.task.reporter.map(_.name).getOrElse("") }} さんの問い合わせ ・ <span :title="Fmt.dateTime(d.task.createdAt)">{{ Fmt.at(d.task.createdAt) }}</span>
        <template v-if="d.task.assignee.isDefined"> ・ 担当 {{ d.task.assignee.map(_.name).getOrElse("") }}</template>
      </p>
      <div v-if="d.watchers.isDefined" class="watchers small">
        <span class="muted">ウォッチしているエージェント</span>
        <span v-for="w in d.watchers.getOrElse(Nil)" :key="w.id" class="watcher"><Avatar :user="Some(person(w))" :size="20" /> {{ w.name }}</span>
        <span v-if="d.watchers.exists(_.isEmpty)" class="muted">いません</span>
      </div>
      <p v-if="d.agent" class="muted small">エージェントとして表示しています。内部メモはここには出ません。<RouterLink :to='"/tasks/" + d.task.key'>タスクの画面へ →</RouterLink></p>

      <dl v-if="d.fields.nonEmpty" class="card fields">
        <template v-for="f in d.fields"><dt class="muted small">{{ f.name }}</dt>
          <dd v-if='f.kind == "url"'><a :href="Fmt.href(HelpFields.show(f.value, f.kind))" target="_blank" rel="noopener noreferrer">{{ HelpFields.show(f.value, f.kind) }}</a></dd>
          <dd v-else>{{ HelpFields.show(f.value, f.kind) }}</dd></template>
      </dl>
      <div v-if="d.canEdit && !s.editing.v" class="row desc-head"><span class="grow"></span>
        <button class="ghost small" @click="startEdit(s, d)">✏️ 件名・本文を編集</button></div>
    </template>
    <template v-for="i in s.ident.mapC(_.toList)">
      <form v-if="s.editing" class="card desc-edit" @submit.prevent="saveEdit(s, props)">
        <label class="field"><span>件名</span><input type="text" v-model="s.editTitle" required></label>
        <RichEditor :emoji="true" :content="s.descContent.v" :taskId="Some(i.id)" :uploadUrl="descUploadUrl(i)" :files="Help.files(props.taskKey)"
          :onReady="h => s.descEditor := Some(h)" :onChange="_ => s.descChanged := true" :onSubmit="_ => saveEdit(s, props)" />
        <div class="row actions"><span class="grow"></span><button type="button" class="small" @click="s.editing := false">キャンセル</button>
          <button type="submit" class="primary small" :disabled="s.act.busy">保存</button></div>
      </form>
    </template>
    <template v-for="d in s.detail.mapC(_.toList)">
      <div v-if="d.descriptionHtml.nonEmpty && !s.editing.v" class="card rich desc" v-html="d.descriptionHtml" v-rich="d.descriptionHtml"></div>

      <section v-if="d.attachments.nonEmpty" class="atts">
        <a v-for="a in d.attachments" :key="a.id" :href="a.url" target="_blank" rel="noopener" class="att">
          <img v-if='a.contentType.startsWith("image/")' :src="a.url" alt="" loading="lazy">
          <span v-else>📄</span> <span class="small">{{ a.fileName }}</span>
        </a>
      </section>
    </template>

    <template v-for="i in s.ident.mapC(_.toList)">
      <section v-if="showShares(s)" class="card shares">
        <div class="row"><b>共有</b><span class="muted small grow">共有したグループや人もこの問い合わせを見られ、更新の通知が届きます</span></div>
        <div class="chips">
          <span v-for="c in s.shares.mapC(_.toList.flatMap(_.current))" :key="c.groupId" class="chip">👥 {{ c.name }}
            <button v-if="c.removable" class="ghost small x" @click="removeShare(s, props, c.groupId)" title="共有をやめる">×</button></span>
          <span v-for="u in s.shares.mapC(_.toList.flatMap(_.users))" :key="u.userId" class="chip">👤 {{ u.name }}
            <button v-if="u.removable" class="ghost small x" @click="removeShareUser(s, props, u.userId)" title="共有をやめる">×</button></span>
          <span v-if="s.shares.mapC(_.exists(x => x.current.isEmpty && x.users.isEmpty))" class="muted small">まだ共有していません</span>
        </div>
        <Combo v-if="canShare(s)" :live="Some(shareOpts(s))" :small="true" :keep="false" placeholder="＋ グループや同じグループの人に共有"
          :onChange="v => addShare(s, props, v)" />
      </section>
    </template>

    <template v-for="i in s.ident.mapC(_.toList)">
      <h2>やりとり</h2>
      <div class="thread">
        <HelpComment v-for="c in comments(s)" :key="c.id" :c="c" :taskKey="props.taskKey" :taskId="i.id"
          :canEdit="s.detail.v.exists(_.canEditComments)" :canDelete="s.detail.v.exists(_.canDeleteComments)" :editing="s.editingComment.v.contains(c.id)"
          :uploadUrl="replyUploadUrl(i)" :onEdit="e => s.editingComment := e"
          :onChanged="n => changed(s, n)" :onRemoved="id => updateComments(s, _.filterNot(_.id == id))" />
        <p v-if="comments(s).mapC(_.isEmpty)" class="muted">まだ返信はありません。担当者から返信があると通知でお知らせします。</p>
      </div>
    </template>

    <template v-for="i in s.ident.mapC(_.toList)">
      <div class="reply">
        <RichEditor :emoji="true" placeholder="返信を書く（@でメンション、画像は貼り付けで添付、Ctrl+Enter で送信）" :taskId="Some(i.id)" :uploadUrl="replyUploadUrl(i)" :files="Help.files(props.taskKey)"
          :mentionUrl='Some("/api/help/tasks/" + i.id + "/mention-options")'
          :onReady="h => s.editor := Some(h)" :onSubmit="_ => reply(s, props)" />
        <div class="row actions">
          <label class="btn small">📎 ファイルを添付<input type="file" multiple class="hidden" @change="upload(s, props, event)"></label>
          <span v-if="s.upload.busy" class="muted small">アップロード中…</span>
          <span class="grow"></span>
          <button class="small" @click="watchToggle(s, props)">{{ watchLabel(s) }}</button>
          <button class="primary" :disabled="s.act.busy" @click="reply(s, props)">返信する</button>
        </div>
      </div>
    </template>
  </div>
</template>

<style scoped>
.top { align-items: center; gap: .7rem; }
.top h1 { margin: .2rem 0; }
.badge { flex: none; color: #fff; font-size: .8rem; padding: .2rem .7rem; border-radius: 999px; white-space: nowrap; }
.watchers { display: flex; flex-wrap: wrap; align-items: center; gap: .3rem .8rem; margin: .5rem 0; }
.watcher { display: inline-flex; align-items: center; gap: .3rem; }
.desc { padding: 1rem; margin: 1rem 0; }
.atts { display: flex; flex-wrap: wrap; gap: .6rem; margin: .6rem 0 1rem; }
.att { display: inline-flex; align-items: center; gap: .3rem; border: 1px solid var(--line); border-radius: 8px; padding: .3rem .5rem; color: var(--fg); }
.att img { width: 56px; height: 56px; object-fit: cover; border-radius: 4px; }
.thread { display: flex; flex-direction: column; gap: .7rem; margin-bottom: 1rem; }
.reply { margin-top: 1rem; }
.fields { display: grid; grid-template-columns: max-content 1fr; gap: .3rem 1rem; padding: .8rem 1rem; margin: 1rem 0 0; }
.fields dt { margin: 0; } .fields dd { margin: 0; white-space: pre-wrap; }
.shares { padding: .7rem 1rem; margin: .5rem 0 1rem; display: flex; flex-direction: column; gap: .4rem; }
.chips { display: flex; flex-wrap: wrap; gap: .35rem; align-items: center; }
.x { padding: 0 .2rem; margin-left: .1rem; }
.actions { margin-top: .5rem; gap: .5rem; align-items: center; flex-wrap: wrap; }
</style>
