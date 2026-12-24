<script lang="scala">
import skea.web.*
import org.scalajs.dom
import skea.shared.*

// コメントのリアクション（付いているもの・「☺＋」で足す）. タスクの画面と窓口で共通.
// path はコメントの API のパス（/api/comments/ID・窓口の /api/help/tasks/KEY/comments/ID）
case class Props(reactions: List[ReactionDto], path: String, onChanged: List[ReactionDto] => Unit)

case class State(picker: RV[Boolean] = RV(false), down: RV[Boolean] = RV(false))

def initState() = State()

def reacted(r: ReactionDto): Boolean = r.users.exists(u => Store.myId.contains(u.id))

/** リアクションを付ける・外す（自分が付けていれば外す）. */
def react(s: State, props: Props, emoji: String): Unit = {
  s.picker := false
  val on = !props.reactions.exists(r => r.emoji == emoji && reacted(r))
  // 付いているものを押したときも「最近」に入れる
  if (on) sbirds.web.RecentEmojis.use(emoji)
  Toasts.report(Api.react(props.path, emoji, on))(props.onChanged)
}

/** 選ぶ画面を開く・閉じる. 上に入りきらなければ（画面の上のほうのコメント）、ヘッダーに隠れないように下に開く. */
def toggle(s: State, e: dom.Event): Unit = {
  s.down := e.currentTarget.asInstanceOf[dom.HTMLElement].getBoundingClientRect().top < 380
  s.picker := !s.picker.v
}

def chipClass(r: ReactionDto): String = if (reacted(r)) "react on" else "react"
def names(r: ReactionDto): String = r.users.map(_.name).mkString("、") + Reactions.customName(r.emoji).fold("")(n => s"（:$n:）")
</script>

<template>
  <div class="foot">
    <button v-for="r in props.reactions" :key="r.emoji" type="button" :class="chipClass(r)" :data-tip="names(r)" :aria-label="names(r)" @click="react(s, props, r.emoji)">
      <img v-if="Emojis.image(r.emoji).isDefined" :src='Emojis.image(r.emoji).getOrElse("")' :alt="r.emoji" class="cemoji">
      <template v-else>{{ r.emoji }}</template> {{ r.users.size }}</button>
    <span class="pick-wrap">
      <button type="button" class="ghost small add-react" title="リアクション" @click="toggle(s, event)">☺＋</button>
      <EmojiPicker :categories="Reactions.categories" :down="s.down.v" v-if="s.picker" :onPick="e => react(s, props, e)" :onClose="_ => s.picker := false" />
    </span>
  </div>
</template>

<style scoped>
.foot { display: flex; gap: .3rem; align-items: center; flex-wrap: wrap; margin-top: .25rem; }
.react { font-size: .9rem; padding: .12rem .55rem; border-radius: 999px; gap: .3rem; line-height: 1.3; }
.react.on { border-color: var(--accent); background: var(--accent-weak); color: var(--accent); }
/* 付けた人の一覧: ブラウザの title は出るまで待たされるので、自前ですぐ出す（stui と同じ） */
.react { position: relative; }
.react[data-tip]::after { content: attr(data-tip); position: absolute; left: 0; bottom: calc(100% + 6px); z-index: 50;
  width: max-content; max-width: 280px; padding: .3rem .55rem; border-radius: 6px; background: var(--fg); color: var(--bg);
  font-size: .78rem; line-height: 1.45; white-space: normal; text-align: left; pointer-events: none;
  opacity: 0; visibility: hidden; transition: opacity .08s; box-shadow: var(--shadow); }
.react[data-tip]:hover::after, .react[data-tip]:focus-visible::after { opacity: 1; visibility: visible; transition-delay: .05s; }
.add-react { opacity: .55; font-size: .9rem; }
.foot:hover .add-react, .add-react:focus-visible { opacity: 1; }
.pick-wrap { position: relative; }
.cemoji { width: 20px; height: 20px; object-fit: contain; vertical-align: -4px; }
</style>
