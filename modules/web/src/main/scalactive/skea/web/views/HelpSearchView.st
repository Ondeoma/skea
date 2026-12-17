<script lang="scala">
import skea.web.*
import skea.web.parts.*

// ヘルプデスク: 参加しているすべての窓口をまたいで問い合わせを探す（ヘッダの検索欄・🔍 から開く. 窓口を選んで絞れる）
def mounted(): Unit = pageTitle("問い合わせを検索")
</script>

<template>
  <div class="page narrow">
    <h1>問い合わせを検索</h1>
    <HelpSearchPanel />
  </div>
</template>
