<script lang="scala">
import skea.web.*
import skea.web.parts.*

// 横断検索（すべてのプロジェクト）. "ユーザ"として参加している窓口の問い合わせも、同じ文字で探して下に出す
case class State(q: RV[String] = RV(""))

def initState() = State()

def initial(): String = Router.queryParam("q").v.getOrElse("")

def mounted(): Unit = pageTitle("検索")
</script>

<template>
  <div class="page">
    <h1>タスクを検索</h1>
    <TaskSearch :initial="initial()" :onRun="q => s.q := q" />
    <PortalHits :q="s.q" />
  </div>
</template>
