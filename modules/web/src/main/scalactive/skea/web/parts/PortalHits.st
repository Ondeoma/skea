<script lang="scala">
import skea.web.*
import skea.shared.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

// 全体の検索（/search）の下に出す、"ユーザ"として参加している窓口の問い合わせ（自分に見えるものだけ. 押すと窓口の画面で開く）.
// エージェントの検索とは別に、窓口の検索（/api/help/search）で同じ文字を探す. 窓口の検索で使えない条件なら出さない
case class Props(q: RV[String])

case class State(hits: RV[List[HelpHitDto]] = RV(Nil),
                 total: RV[Int] = RV(0),
                 error: RV[Option[String]] = RV(None))

def initState() = State()

val Limit = 50

/** "ユーザ"として参加している窓口. */
def portals = Store.helpProjects.mapC(_.filter(_.role.contains(Roles.Requester)))

def load(s: State, props: Props): Unit = portals.v.map(_.key) match {
  case Nil  => s.hits := Nil; s.total := 0
  case keys =>
    val q = (s"project:${keys.mkString(",")}" :: props.q.v.trim :: Nil).filter(_.nonEmpty).mkString(" ")
    Api.get[HelpSearchResultDto]("/api/help/search" + Api.query("q" -> Some(q), "limit" -> Some(Limit.toString))).foreach { r =>
      s.hits := r.hits; s.total := r.total; s.error := r.error
    }
}

def mounted(s: State, props: Props): Unit = {
  load(s, props)
  watch(props.q, false)((_, _) => load(s, props))
  watch(portals, false)((_, _) => load(s, props))
}

def shown(s: State) = computed { portals.v.nonEmpty && (s.hits.v.nonEmpty || s.error.v.isDefined) }
def portalName(t: HelpTaskDto): String = Store.helpProjects.v.find(_.projectId == t.projectId).map(_.name).getOrElse("")
def moreLink(props: Props): String = { val q = props.q.v; "/help/search" + (if (q.isEmpty) "" else "?q=" + Api.enc(q)) }
def more(s: State) = s.total.mapC(_ > Limit)
</script>

<template>
  <section v-if="shown(s)" class="phits">
    <div class="row"><h2>問い合わせ窓口（ユーザとして参加）</h2><span class="muted small">{{ s.total.mapC(n => s"$n 件") }}</span><span class="grow"></span>
      <RouterLink :to="moreLink(props)" class="small">問い合わせの検索で開く →</RouterLink></div>
    <p v-if="s.error.mapC(_.isDefined)" class="muted small">窓口の検索では使えない条件があるため、問い合わせは探していません（{{ s.error.mapC(_.getOrElse("")) }}）</p>
    <div class="table-wrap">
      <table class="list">
        <tbody>
          <tr v-for="h in s.hits" :key="h.task.id" class="clickable" @click='Router.go("/help/t/" + h.task.key)'>
            <td class="key nowrap">{{ h.task.key }}</td>
            <td>{{ h.task.title }} <span v-if="h.fuzzy" class="badge">あいまい</span><div class="muted small">{{ portalName(h.task) }}</div>
              <div v-if="h.snippet.isDefined" class="muted small" v-html='h.snippet.getOrElse("")'></div></td>
            <td class="nowrap small"><span class="dot" :style='"background:" + h.task.statusColor'></span> {{ h.task.statusName }}</td>
            <td class="muted small nowrap">{{ Fmt.ago(h.task.updatedAt) }}</td>
          </tr>
        </tbody>
      </table>
    </div>
    <p v-if="more(s)" class="small muted">ほかにもあります。「問い合わせの検索で開く」から続きを見られます。</p>
  </section>
</template>

<style scoped>
.phits { margin-top: 1.5rem; }
.phits .row { align-items: baseline; gap: .6rem; }
.dot { width: .55rem; height: .55rem; border-radius: 50%; display: inline-block; }
</style>
