<script lang="scala">
import skea.web.*
import org.scalajs.dom
import skea.shared.*

import java.util.UUID

// コメント1件（本文・編集・削除・リアクション）. リアクションの欄は窓口（HelpComment）と共通の ReactionBar
case class Props(c: CommentDto, taskId: UUID, taskKey: String, projectId: UUID, canEdit: Boolean, isAdmin: Boolean,
                 highlight: String, editing: Boolean, onEdit: Option[UUID] => Unit, onChanged: CommentDto => Unit,
                 onRemoved: UUID => Unit)

case class State(editor: RV[Option[EditorHandle]] = RV(None))

def initState() = State()

def save(s: State, props: Props): Unit = s.editor.v.foreach { ed =>
  Toasts.report(Api.updateComment(props.c.id, Editor.fromJs(ed.getJSON()))) { n =>
    props.onEdit(None)
    props.onChanged(n.copy(reactions = props.c.reactions))
    Store.changed()
  }
}

def remove(props: Props): Unit =
  Dialog.confirm("このコメントを削除しますか？", "削除する") {
    Toasts.report(Api.delete(s"/api/comments/${props.c.id}")) { _ => props.onRemoved(props.c.id); Store.changed() }
  }

/** 窓口の"ユーザ"に見せるかを切り替える（公開にするときは確かめる. 通知はしない）. */
def setInternal(props: Props, internal: Boolean): Unit = {
  def run() = Toasts.report(Api.setCommentInternal(props.c.id, internal)) { n =>
    props.onChanged(n)
    Store.changed()
  }
  if (internal) run()
  else Dialog.confirm("このコメントを公開しますか？\n問い合わせした\"ユーザ\"に、本文と、本文に貼ったファイルが見えるようになります（通知はしません）。", "公開する")(run())
}

/** コメントの URL（タスクの画面の URL. モーダルで開いていても同じ）. */
def link(props: Props): String = s"/tasks/${props.taskKey}#comment-${props.c.id}"

def copyLink(props: Props): Unit = {
  sbirds.web.Dom.copy(dom.window.location.origin + link(props), "コメントへのリンクをコピーしました")
  // タスクの画面のときだけアドレスバーにも付ける（カンバンなどのモーダルでは URL を変えない）
  if (dom.window.location.pathname == s"/tasks/${props.taskKey}") dom.window.history.replaceState(null, "", s"#comment-${props.c.id}")
}

def mine(props: Props): Boolean = props.c.author.exists(a => Store.myId.contains(a.id))
/** 編集・削除のボタンを出すか（自分のもので、プロジェクトの設定で許しているとき. 削除は管理者ならほかの人のものも）. */
def project = Store.meta.v.map(_.project)
def editable(props: Props): Boolean = props.canEdit && mine(props) && project.forall(_.commentEdit)
def removable(props: Props): Boolean = props.canEdit && (props.isAdmin || mine(props) && project.forall(_.commentDelete))
def cls(props: Props): String =
  (if (props.highlight == s"comment-${props.c.id}") "comment hl" else "comment") + (if (props.c.internal) " internal" else "")
def edited(c: CommentDto): String = if (c.updatedAt.toEpochMilli - c.createdAt.toEpochMilli > 1000) "（編集済み）" else ""
def viaLabel(c: CommentDto): String = c.via match {
  case "automation" => "🤖 自動化"
  case "mcp"        => "🤖 AI（MCP）"
  case "api"        => "API"
  case _            => ""
}
</script>

<template>
  <div :id='"comment-" + props.c.id' :class="cls(props)">
    <Avatar :user="props.c.author.map(person)" :size="30" />
    <div class="body">
      <div class="head">
        <b>{{ props.c.author.map(_.name).getOrElse("（削除されたユーザー）") }}</b>
        <a :href="link(props)" class="muted small" @click.prevent="copyLink(props)" :title='Fmt.dateTime(props.c.createdAt) + "（押すとリンクをコピー）"'>{{ Fmt.at(props.c.createdAt) }}</a>
        <span class="muted small">{{ edited(props.c) }} {{ viaLabel(props.c) }}</span>
        <span v-if="props.c.internal" class="badge-internal" title="問い合わせした&quot;ユーザ&quot;には見えません">🔒 内部メモ</span>
        <span class="grow"></span>
        <button v-if="props.canEdit && Store.helpdesk.v" class="ghost small" @click="setInternal(props, !props.c.internal)">{{ if (props.c.internal) "公開にする" else "内部にする" }}</button>
        <button v-if="editable(props)" class="ghost small" @click="props.onEdit(Some(props.c.id))">編集</button>
        <button v-if="removable(props)" class="ghost small" @click="remove(props)">削除</button>
      </div>
      <div v-if="!props.editing" class="rich" v-html="props.c.html" v-rich="props.c.html"></div>
      <div v-if="props.editing">
        <RichEditor :emoji="true" :content="Some(props.c.body)" :projectId="Some(props.projectId)" :taskId="Some(props.taskId)" :autofocus="true"
          :uploadUrl="Comments.uploadUrl(props.projectId)" :files="Comments.files(props.taskKey)" :onReady="h => s.editor := Some(h)" :onSubmit="_ => save(s, props)" />
        <div class="row actions"><button class="primary small" @click="save(s, props)">保存</button><button class="small" @click="props.onEdit(None)">キャンセル</button></div>
      </div>
      <ReactionBar v-if="!props.editing" :reactions="props.c.reactions" :path='"/api/comments/" + props.c.id' :onChanged="rs => props.onChanged(props.c.copy(reactions = rs))" />
    </div>
  </div>
</template>

<style scoped>
.comment { display: flex; gap: .7rem; padding: .6rem .5rem; border-radius: 8px; }
.comment.hl { background: var(--accent-weak); }
.comment.internal { background: var(--internal-bg); border-left: 3px solid #d97706; }
.badge-internal { font-size: .72rem; padding: .05rem .45rem; border-radius: 999px; background: #b45309; color: #fff; }
.body { flex: 1; min-width: 0; }
.head { display: flex; gap: .5rem; align-items: center; flex-wrap: wrap; margin-bottom: .2rem; }
.actions { margin-top: .4rem; }
</style>
