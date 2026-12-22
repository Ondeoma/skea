<script lang="scala">
import skea.web.*
import skea.shared.*

// 全プロジェクト共通のリポジトリ連携の使い方（プロジェクトの設定と管理画面）
case class Props(usage: ScmUsage, onSave: ScmUsage => Unit)

case class State(mode: RV[String], repos: RV[String])

def initState(props: Props) = State(RV(props.usage.mode), RV(props.usage.repos.mkString("\n")))

def label(mode: String): String = mode match {
  case ScmUsage.Off      => "使わない"
  case ScmUsage.Selected => "選んだリポジトリだけ"
  case _                 => "使う"
}
val modes = List(ScmUsage.On, ScmUsage.Selected, ScmUsage.Off)

def input(s: State): ScmUsage = ScmUsage(s.mode.v, s.repos.v.linesIterator.toList)
/** 保存できる（変わっていて、正しい）か. */
def changed(s: State, props: Props) = computed { ScmUsage.clean(input(s)).exists(_ != props.usage) }
def save(s: State, props: Props): Unit = ScmUsage.clean(input(s)).foreach(props.onSave)
def chip(s: State, m: String) = s.mode.mapC(x => if (x == m) "chip active" else "chip")
</script>

<template>
  <form class="usage" @submit.prevent="save(s, props)">
    <div class="chips"><button v-for="m in modes" type="button" :class="chip(s, m)" @click="s.mode := m">{{ label(m) }}</button></div>
    <label v-if="s.mode.mapC(_ == ScmUsage.Selected)" class="field"><span>使うリポジトリ（owner/repo を 1 行に 1 つ）</span>
      <textarea v-model="s.repos" rows="4" placeholder="example/app"></textarea></label>
    <p v-if="s.mode.mapC(_ != ScmUsage.On)" class="muted small">対象でないリポジトリのコミットなどは、新しくリンクされず、すでにリンクされたものも見えなくなります（「使う」に戻すと、また見えます）。</p>
    <div><button type="submit" class="primary small" :disabled="changed(s, props).mapC(!_)">保存</button></div>
  </form>
</template>

<style scoped>
.usage { display: grid; gap: .5rem; margin-top: .6rem; }
</style>
