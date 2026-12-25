<script lang="scala">
import skea.web.*
import skea.shared.*

import java.util.UUID

// 窓口の問い合わせのやりとり 1 件（本文・リアクション・自分のコメントの編集と削除）.
// 関数の props（毎回新しくなるもの）は足さない: 詳細が変わるたびに作り直され、編集の書きかけが消える.
// canEdit・canDelete はプロジェクトの設定（エージェントと"ユーザ"で別. サーバーが見ている人に合わせて返す）
case class Props(c: CommentDto, taskKey: String, taskId: UUID, canEdit: Boolean, canDelete: Boolean, editing: Boolean,
                 uploadUrl: Option[String], onEdit: Option[UUID] => Unit, onChanged: CommentDto => Unit, onRemoved: UUID => Unit)

case class State(editor: RV[Option[EditorHandle]] = RV(None), act: ActionState)

def initState() = State(act = useAction())

def path(props: Props): String = s"/api/help/tasks/${Api.enc(props.taskKey)}/comments/${props.c.id}"
def mine(props: Props): Boolean = props.c.author.exists(a => Store.myId.contains(a.id))
def bubble(props: Props): String = (if (mine(props)) "msg mine" else "msg") + (if (props.editing) " editing" else "")

def save(s: State, props: Props): Unit = s.editor.v.foreach { ed =>
  if (ed.isEmpty()) Toasts.show("コメントを入力してください", error = true)
  else if (!s.act.busy.v)
    Toasts.report(s.act.run(Api.put[CommentDto](path(props), io.circe.Json.obj("body" -> Editor.fromJs(ed.getJSON()))))) { n =>
      props.onEdit(None)
      props.onChanged(n)
    }
}

def remove(props: Props): Unit =
  Dialog.confirm("このコメントを削除しますか？", "削除する") {
    Toasts.report(Api.delete(path(props)))(_ => props.onRemoved(props.c.id))
  }
</script>

<template>
  <div :id='"comment-" + props.c.id' :class="bubble(props)">
    <div class="who"><Avatar :user="props.c.author.map(person)" :size="22" /> <b>{{ props.c.author.map(_.name).getOrElse("") }}</b>
      <span class="muted small"><span :title="Fmt.dateTime(props.c.createdAt)">{{ Fmt.at(props.c.createdAt) }}</span> {{ CommentItem.edited(props.c) }}</span>
      <span class="own">
        <button v-if="mine(props) && props.canEdit && !props.editing" type="button" class="ghost small" @click="props.onEdit(Some(props.c.id))">編集</button>
        <button v-if="mine(props) && props.canDelete && !props.editing" type="button" class="ghost small" @click="remove(props)">削除</button>
      </span>
    </div>
    <div v-if="!props.editing" class="rich" v-html="props.c.html" v-rich="props.c.html"></div>
    <div v-if="props.editing">
      <RichEditor :emoji="true" :content="Some(Help.forEdit(props.c.body))" :taskId="Some(props.taskId)" :autofocus="true" :uploadUrl="props.uploadUrl" :files="Help.files(props.taskKey)"
        :mentionUrl='Some("/api/help/tasks/" + props.taskId + "/mention-options")'
        :onReady="h => s.editor := Some(h)" :onSubmit="_ => save(s, props)" />
      <div class="row actions"><button type="button" class="primary small" :disabled="s.act.busy" @click="save(s, props)">保存</button>
        <button type="button" class="small" @click="props.onEdit(None)">キャンセル</button></div>
    </div>
    <ReactionBar v-if="!props.editing" :reactions="props.c.reactions" :path="path(props)" :onChanged="rs => props.onChanged(props.c.copy(reactions = rs))" />
  </div>
</template>

<style scoped>
.msg { border: 1px solid var(--line); border-radius: 12px; padding: .6rem .9rem; background: var(--card); max-width: 92%; }
.msg.mine { align-self: flex-end; background: var(--accent-weak); border-color: transparent; }
.msg.editing { width: 92%; }
.who { display: flex; align-items: center; gap: .4rem; margin-bottom: .3rem; flex-wrap: wrap; }
.own { white-space: nowrap; margin-left: auto; }
.actions { margin-top: .5rem; gap: .5rem; }
</style>
