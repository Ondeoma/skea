<script lang="scala">
import skea.web.*
import skea.shared.*

// 「😀」のボタン: 絵文字（カスタム絵文字は「:名前:」）を選んで onPick に渡す（エディタのカーソルの位置に入れる. stui の投稿欄と同じ）.
// RichEditor（emoji）がエディタのツールバーに置く. down なら選ぶ画面を下に開く
case class Props(onPick: String => Unit, down: Boolean = false)

case class State(picker: RV[Boolean] = RV(false))

def initState() = State()

def pick(s: State, props: Props, e: String): Unit = {
  s.picker := false
  props.onPick(e)
}
</script>

<template>
  <span class="pick-wrap">
    <button type="button" class="sk-tb emoji-btn" title="絵文字を入れる" @click="s.picker := !s.picker.v">😀</button>
    <EmojiPicker :categories="Reactions.categories" :down="props.down" v-if="s.picker" :onPick="e => pick(s, props, e)" :onClose="_ => s.picker := false" />
  </span>
</template>

<style scoped>
.pick-wrap { position: relative; display: inline-flex; }
.emoji-btn { font-size: 1rem; line-height: 1; }
</style>
