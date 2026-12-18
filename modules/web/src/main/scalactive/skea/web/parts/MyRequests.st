<script lang="scala">
import skea.web.*
import skea.shared.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

// 自分が起票した問い合わせ（"ユーザ"として参加している窓口のもの. 新しく更新された順）. TOP（/）と窓口のトップ（/help）に出す
case class Props(limit: Int = 10)

case class State(hits: RV[List[HelpHitDto]] = RV(Nil),
                 total: RV[Int] = RV(0),
                 loaded: RV[Boolean] = RV(false))

def initState() = State()

/** "ユーザ"として参加している窓口. */
def portals = Store.helpProjects.mapC(_.filter(_.role.contains(Roles.Requester)))

def load(s: State, props: Props): Unit = portals.v.map(_.key) match {
  case Nil  => ()
  case keys => Api.myRequests(keys, props.limit).foreach { r => s.hits := r.hits; s.total := r.total; s.loaded := true }
}

def mounted(s: State, props: Props): Unit = {
  load(s, props)
  watch(portals, false)((_, _) => load(s, props))
  watch(Store.tick, false)((_, _) => load(s, props))
}

def shown = portals.mapC(_.nonEmpty)
def portalName(t: HelpTaskDto): String = Store.helpProjects.v.find(_.projectId == t.projectId).map(_.name).getOrElse("")
def more(s: State, props: Props) = s.total.mapC(_ > props.limit)
def isEmpty(s: State) = computed { s.loaded.v && s.hits.v.isEmpty }
def isDone(t: HelpTaskDto): Boolean = t.statusCategory == StatusCategory.Done
</script>

<template>
  <section v-if="shown" class="myreq">
    <div class="row"><h2>自分が起票した問い合わせ</h2><span class="grow"></span>
      <RouterLink to="/help/search?q=is:mine" class="small">すべて見る →</RouterLink></div>
    <div class="table-wrap">
      <table class="list">
        <tbody>
          <tr v-for="h in s.hits" :key="h.task.id" class="clickable" @click='Router.go("/help/t/" + h.task.key)'>
            <td class="key nowrap">{{ h.task.key }}</td>
            <td>{{ h.task.title }}<div class="muted small">{{ portalName(h.task) }}</div></td>
            <td class="nowrap"><span class="status" :class='if (isDone(h.task)) "done" else ""'><span class="dot" :style='"background:" + h.task.statusColor'></span>{{ h.task.statusName }}</span></td>
            <td class="muted small nowrap">{{ Fmt.ago(h.task.updatedAt) }}</td>
          </tr>
          <tr v-if="isEmpty(s)"><td class="empty">起票した問い合わせはありません</td></tr>
        </tbody>
      </table>
    </div>
    <p v-if="more(s, props)" class="small muted">ほかに {{ s.total.mapC(n => (n - props.limit).toString) }} 件あります</p>
  </section>
</template>

<style scoped>
.myreq { margin-bottom: 1.2rem; }
.status { display: inline-flex; align-items: center; gap: .3rem; font-size: .8rem; }
.status.done { color: var(--muted); }
.dot { width: .55rem; height: .55rem; border-radius: 50%; display: inline-block; }
</style>
