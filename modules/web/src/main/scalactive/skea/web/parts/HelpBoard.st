<script lang="scala">
import skea.web.*
import skea.shared.*

import java.util.UUID
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

// 窓口のカンバン（"ユーザ"に見える問い合わせを、ステータスの列に並べる. 見るだけで、カードを押すと問い合わせを開く）.
// 完了の列は、最近 30 日に更新したものだけを出す（古いものは一覧の検索で探す）.
case class Props(projectId: UUID)

case class State(tasks: RV[List[HelpTaskDto]] = RV(Nil),
                 loaded: RV[Boolean] = RV(false),
                 scope: RV[String] = RV("all"))

def initState() = State()

val DoneDays = 30

def load(s: State, props: Props): Unit =
  Api.helpTasks(props.projectId, done = true).foreach { ts => s.tasks := ts; s.loaded := true }

def mounted(s: State, props: Props): Unit = {
  load(s, props)
  watch(Store.tick, false)((_, _) => load(s, props))
}

/** 出すタスク（自分の問い合わせだけ・完了は最近のものだけ）. */
def shown(s: State) = computed {
  val since = scala.scalajs.js.Date.now() - DoneDays * 86400000.0
  s.tasks.v.filter(t => (s.scope.v != "mine" || t.mine) &&
    (t.statusCategory != StatusCategory.Done || t.updatedAt.toEpochMilli >= since))
}

/** 列（ステータス. 並びはプロジェクトの順. 問い合わせのないステータスは出さない）. */
def columns(s: State) = computed {
  shown(s).v.groupBy(t => (t.statusPosition, t.statusName, t.statusColor, t.statusCategory)).toList.sortBy(_._1._1)
    .map((k, ts) => (k._2, k._3, k._4, ts.sortBy(t => -t.updatedAt.toEpochMilli)))
}
def isEmpty(s: State) = computed { s.loaded.v && shown(s).v.isEmpty }
def scopeClass(s: State, v: String) = s.scope.mapC(x => if (x == v) "chip active" else "chip")
</script>

<template>
  <div class="hboard">
    <div class="row scope">
      <button type="button" :class='scopeClass(s, "all")' @click='s.scope := "all"'>見られるものすべて</button>
      <button type="button" :class='scopeClass(s, "mine")' @click='s.scope := "mine"'>自分の問い合わせ</button>
      <span class="grow"></span>
      <span class="muted small">完了は最近 {{ DoneDays }} 日に更新したものだけ</span>
    </div>
    <p v-if="isEmpty(s)" class="muted">問い合わせはありません</p>
    <div class="cols">
      <section v-for="c in columns(s)" :key="c._1" class="col">
        <header><span class="dot" :style='"background:" + c._2'></span>{{ c._1 }} <span class="muted">{{ c._4.size }}</span></header>
        <RouterLink v-for="t in c._4" :key="t.id" :to='"/help/t/" + t.key' class="hcard">
          <div class="ttl">{{ t.title }}</div>
          <div class="meta muted small">
            <span class="key">{{ t.key }}</span>
            <span>{{ if (t.mine) "自分の問い合わせ" else "共有されたもの" }}</span>
            <span class="grow"></span>
            <span :title="Fmt.dateTime(t.updatedAt)">{{ Fmt.ago(t.updatedAt) }}</span>
          </div>
        </RouterLink>
      </section>
    </div>
  </div>
</template>

<style scoped>
.scope { gap: .35rem; align-items: center; margin-bottom: .6rem; }
.cols { display: grid; grid-auto-flow: column; grid-auto-columns: minmax(220px, 1fr); gap: .7rem; overflow-x: auto; padding-bottom: .4rem; }
.col { background: var(--col); border-radius: 10px; padding: .5rem; min-height: 120px; display: flex; flex-direction: column; gap: .4rem; }
.col header { font-weight: 600; font-size: .9rem; display: flex; align-items: center; gap: .4rem; padding: .1rem .2rem .3rem; }
.dot { width: .6rem; height: .6rem; border-radius: 50%; flex: none; }
.hcard { display: block; background: var(--card); border: 1px solid var(--line); border-radius: 8px; padding: .5rem .6rem; color: inherit; text-decoration: none; }
.hcard:hover { border-color: var(--accent); }
.ttl { font-size: .9rem; margin-bottom: .3rem; word-break: break-word; }
.meta { display: flex; gap: .5rem; align-items: center; }
</style>
