<script lang="scala">
import skea.web.*
import skea.web.parts.*

// プロジェクトのタスク一覧（検索と同じ画面をプロジェクトに絞って使う）
def key: Option[String] = Store.meta.v.map(_.project.key)

// 絞り込みは URL の ?q= に持つ（無ければ未完了を並び順で）
def initial(): String = UrlState.getOr("q", "is:open order:rank")

def mounted(): Unit = pageTitle("一覧")
</script>

<template>
  <div class="page wide">
    <TaskSearch :projectKey="key" :initial="initial()" />
  </div>
</template>
