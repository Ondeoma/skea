<script lang="scala">
import skea.web.*
import skea.shared.*

import org.scalajs.dom
import scala.util.Try

// リポジトリ連携の取得が止まっていることを、システム管理者の画面の上に出す帯（直るまで出す. 閉じると、その日は同じものを出さない）
case class State(closed: RV[String] = RV(""))

private val Key = "skea-scm-alert-closed"
def initState() = State(RV(Try(Option(dom.window.localStorage.getItem(Key))).toOption.flatten.getOrElse("")))

/** 今日・止まっている連携とそのわけ. どれかが変われば、閉じていてもまた出す. */
private def signature(as: List[ScmAlertDto]): String =
  (Fmt.today() :: as.map(a => s"${a.id}:${a.auth}").sorted).mkString(",")

def shown(s: State) = computed {
  val as = Store.scmAlerts.v
  if (as.isEmpty || !Store.me.v.exists(_.isAdmin) || s.closed.v == signature(as)) Nil else as
}
def close(s: State): Unit = {
  s.closed := signature(Store.scmAlerts.v)
  Try(dom.window.localStorage.setItem(Key, s.closed.v))
}

def name(a: ScmAlertDto): String =
  s"${RepoList.label(a.provider)} の「${RepoList.rangeName(a.name, a.allRepos)}」" + a.projectKey.fold("（全プロジェクト共通）")(k => s"（$k）")
def last(a: ScmAlertDto): String = a.lastPolledAt.fold("まだ一度も取得できていません")(t => s"最後の取得 ${Fmt.ago(t)}")

/** 直す画面. 管理画面を開いているときは、タブを切り替えるために読み込み直す. */
def open(a: ScmAlertDto): Unit = {
  val url = a.projectKey.fold("/admin?tab=scm")(k => s"/p/$k/settings/repos")
  if (a.projectKey.isEmpty && dom.window.location.pathname == "/admin") dom.window.location.href = url else Router.go(url)
}
</script>

<template>
  <div v-if="shown(s).mapC(_.nonEmpty)" class="scm-alert" role="alert">
    <div class="items">
      <b>⚠ リポジトリ連携が止まっています</b>
      <div v-for="a in shown(s)" :key="a.id">{{ name(a) }}: {{ a.reason }}<span class="last">（{{ last(a) }}）</span>
        <a href="#" class="open" @click.prevent="open(a)">設定を開く</a></div>
    </div>
    <button class="ghost small" title="今日は出さない（直るまで、明日また出します）" aria-label="今日は出さない" @click="close(s)">×</button>
  </div>
</template>

<style scoped>
.scm-alert { display: flex; align-items: flex-start; gap: .6rem; padding: .4rem .9rem; font-size: .85rem; line-height: 1.5;
  background: color-mix(in srgb, var(--danger) 12%, var(--bg)); border-bottom: 1px solid color-mix(in srgb, var(--danger) 45%, transparent); }
.items { flex: 1; min-width: 0; display: grid; gap: .15rem; max-height: 30vh; overflow-y: auto; overflow-wrap: anywhere; }
.open { white-space: nowrap; margin-left: .3rem; }
.last { opacity: .85; }
</style>
