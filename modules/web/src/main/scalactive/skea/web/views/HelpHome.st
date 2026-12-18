<script lang="scala">
import skea.web.*
import skea.web.parts.*

// ヘルプデスク: 参加している窓口の一覧と、自分が起票した問い合わせ. 窓口をまたぐ検索は /help/search
def mounted(): Unit = pageTitle("問い合わせ")

def none = Store.helpProjects.mapC(_.isEmpty)
</script>

<template>
  <div class="page narrow">
    <h1>問い合わせ窓口</h1>
    <div class="portals">
      <div v-for="p in Store.helpProjects" :key="p.projectId" class="pcard" @click='Router.go("/help/" + p.key)'>
        <div class="pname">{{ p.name }}</div>
        <div class="muted small">{{ p.description }}</div>
      </div>
    </div>
    <p v-if="none" class="muted">参加している窓口はありません。案内された窓口の URL を開いてください。</p>
    <MyRequests :limit="20" />
    <p class="small"><RouterLink to="/board">全体ボード →</RouterLink></p>
  </div>
</template>

<style scoped>
.portals { display: grid; gap: .7rem; margin-bottom: 1.5rem; }
.pcard { display: block; border: 1px solid var(--line); border-radius: 10px; padding: .9rem 1rem; color: var(--fg); background: var(--card); cursor: pointer; }
.pcard:hover { border-color: var(--accent); text-decoration: none; }
.pname { font-weight: 600; margin-bottom: .2rem; }
</style>
