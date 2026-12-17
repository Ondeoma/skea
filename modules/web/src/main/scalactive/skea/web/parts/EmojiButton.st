<script lang="scala">
import skea.web.*
import skea.shared.*

// 「😀」のボタン: 絵文字（カスタム絵文字は「:名前:」）を選んで onPick に渡す（エディタのカーソルの位置に入れる. stui の投稿欄と同じ）
case class Props(onPick: String => Unit)

case class State(picker: RV[Boolean] = RV(false))

def initState() = State()

def pick(s: State, props: Props, e: String): Unit = {
  s.picker := false
  props.onPick(e)
}
</script>

<template>
  <span class="pick-wrap">
    <button type="button" class="ghost small emoji-btn" title="絵文字を入れる" @click="s.picker := !s.picker.v">😀</button>
    <EmojiPicker :categories="Reactions.categories" v-if="s.picker" :onPick="e => pick(s, props, e)" :onClose="_ => s.picker := false" />
  </span>
</template>

<style scoped>
.pick-wrap { position: relative; display: inline-flex; }
.emoji-btn { font-size: 1.05rem; line-height: 1; padding: .2rem .45rem; }
</style>
