<script lang="scala">
import io.github.ondeoma.scalactive.components.routes.RouterComponent
import org.scalajs.dom
import skea.shared.*
import skea.web.parts.*
import skea.web.views.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

// 画面全体の枠: ヘッダー（プロジェクトのタブ・検索・通知・メニュー）と、ルートごとの画面
case class State(ready: RV[Boolean] = RV(false),
                 menu: RV[Boolean] = RV(false),
                 q: RV[String] = RV(""))

def initState() = State()

val routes: PathPatternRoutes = List(
  ("/", _ => HomeView()),
  ("/login", _ => LoginView()),
  ("/p/:key/*", r => ProjectLayout(key = r.pathname.groups("key"))),
  ("/tasks/:key", r => TaskView(taskKey = r.pathname.groups("key"))),
  ("/search", _ => SearchView()),
  ("/board", _ => CrossBoardView()),
  ("/worklogs", _ => WorklogView()),
  ("/notifications", _ => NotificationView()),
  ("/settings", _ => MySettingsView()),
  ("/admin", _ => AdminView()),
  ("/help", _ => HelpHome()),
  ("/help/search", _ => HelpSearchView()),
  ("/help/t/:key", r => HelpTask(taskKey = r.pathname.groups("key"))),
  ("/help/:key", r => HelpPortal(key = r.pathname.groups("key"))),
)

/** 窓口の案内（/help/KEY）はログインしていなくても見られる. */
def isPortal(path: String): Boolean =
  path.matches("^/help/[^/]+/?$") && !path.startsWith("/help/t/") && !path.matches("^/help/search/?$")

/** ログインしている人の情報を読み、プロジェクトと窓口を読む. 問い合わせする"ユーザ"だけの人は窓口の画面にする. */
def start(s: State, me: MeDto): Unit = {
  Store.me := Some(me)
  AppNames.set(me.appNames)
  Observe.setUser(me.id.toString)
  // 本文の「:名前:」をカスタム絵文字の画像にするため、先に一覧を読む
  Emojis.load()
  Store.loadAll().onComplete { r =>
    val path = dom.window.location.pathname
    if (r.toOption.contains(true)) {
      if (path == "/") Router.replace("/help")
      else if (path.startsWith("/tasks/")) Router.replace("/help/t/" + path.stripPrefix("/tasks/") + dom.window.location.hash)
    }
    s.ready := true
  }
  Store.poll()
  Store.connect()
}

def mounted(s: State): Unit = {
  Fallback.install(routes)
  Api.clientConfig().foreach { c =>
    Store.config := Some(c)
    // skiwi・skawau と連携していれば、そのリンクに名前を出す（ログインせずに見られる窓口の案内では読まない）
    if (c.linkServices.nonEmpty && !isPortal(dom.window.location.pathname)) loadLinkTitles()
  }
  val path = dom.window.location.pathname
  if (path.startsWith("/login")) s.ready := true
  else if (isPortal(path)) Api.meOpt().foreach {
    case Some(me) => start(s, me)
    case None     => s.ready := true
  }
  else Toasts.report(Api.me())(me => start(s, me))
}

def search(s: State): Unit = {
  val q = s.q.v.trim
  Router.go("/search?q=" + Api.enc(q))
}

/** 問い合わせの検索（窓口をまたぐ）を開く. */
def helpSearch(s: State): Unit = {
  val q = s.q.v.trim
  Router.go("/help/search" + (if (q.isEmpty) "" else "?q=" + Api.enc(q)))
}

def logout(): Unit = Api.logout().onComplete(r => dom.window.location.href = r.getOrElse("/"))

/** 表示中のプロジェクトのキー（"ユーザ"としてだけ参加している窓口は /help/KEY）. */
def currentKey(href: String): String = {
  val p = new dom.URL(href).pathname
  if (p.startsWith("/p/")) p.drop(3).takeWhile(_ != '/')
  else if (isPortal(p)) p.drop(6).takeWhile(_ != '/').toUpperCase
  else ""
}

/** プロジェクトを開く（エージェントのプロジェクトはボード、"ユーザ"としてだけ参加している窓口は問い合わせの画面）. */
def openProject(k: String): Unit =
  if (Store.projects.v.exists(_.key == k)) Router.go(s"/p/$k/board") else Router.go(s"/help/$k")


def userName = Store.me.mapC(_.map(_.name).getOrElse(""))
def meBrief = Store.me.mapC(_.map(m => Person(m.id.toString, m.name, m.avatarUrl)))
def unreadLabel = Store.unread.mapC(u => if (u.unread > 99) "99+" else u.unread.toString)
def hasUnread = Store.unread.mapC(_.unread > 0)
def loggedIn = Store.me.mapC(_.isDefined)
/** エージェントとしての画面（プロジェクトの切り替え・検索）を出すか. */
def agentUi = computed { Store.me.v.isDefined && !Store.helpOnly.v }
def hasPortals = Store.helpProjects.mapC(_.nonEmpty)
/** 全体ボード（すべてのプロジェクトのタスク）へのリンク. 開いているときは強調する. */
def boardClass = Router.href.mapC(h => if (new dom.URL(h).pathname == "/board") "nav-link active" else "nav-link")
/** 問い合わせする"ユーザ"だけの人の画面（ヘッダに問い合わせの検索を出す）. */
def helpUi = computed { Store.me.v.isDefined && Store.helpOnly.v }
</script>

<template>
  <header class="top">
    <RouterLink v-if="Store.helpOnly.mapC(!_)" to="/" class="logo"><span class="brand"><img :src='AppNames.logo("/logo.svg").v' alt="" height="28" class="brand-logo"><span class="brand-name">{{ AppNames.self }}</span></span></RouterLink>
    <RouterLink v-if="Store.helpOnly" to="/help" class="logo"><span class="brand"><img :src='AppNames.logo("/logo.svg").v' alt="" height="28" class="brand-logo"><span class="brand-name">{{ AppNames.self }}</span></span></RouterLink>
    <div v-if="agentUi" class="psel">
      <Combo :live="Some(Store.projectChoices)" :shows="Some(Router.href.mapC(currentKey))"
        placeholder="プロジェクト…" :small="true" :onChange="k => openProject(k)" />
    </div>
    <span v-if="agentUi" :class="boardClass" title="全体ボード（すべてのプロジェクトのタスク）"><RouterLink to="/board"><span class="nav-icon">▦</span><span class="hide-sp">全体ボード</span></RouterLink></span>
    <div class="spacer"></div>
    <form v-if="agentUi" class="search hide-sp" @submit.prevent="search(s)">
      <input type="search" v-model="s.q" placeholder="タスクを検索（例: ログイン assignee:me）">
    </form>
    <RouterLink v-if="agentUi" to="/search"><span class="icon" title="検索の画面を開く（詳細条件・保存した検索条件）">🔍</span></RouterLink>
    <form v-if="helpUi" class="search hide-sp" @submit.prevent="helpSearch(s)">
      <input type="search" v-model="s.q" placeholder="問い合わせを検索（例: VPN is:open）">
    </form>
    <RouterLink v-if="helpUi" to="/help/search"><span class="icon" title="問い合わせの検索の画面を開く（窓口・詳細条件）">🔍</span></RouterLink>
    <RouterLink v-if="loggedIn" to="/notifications">
      <span class="icon bell" title="通知">🔔<span v-if="hasUnread" class="dot">{{ unreadLabel }}</span></span>
    </RouterLink>
    <AppSwitcher />
    <div v-if="loggedIn" class="me">
      <button class="ghost me-btn" @click="s.menu := !s.menu.v"><Avatar :user="meBrief.v" :size="24" /><span class="hide-sp">{{ userName }} ▾</span></button>
      <div v-if="s.menu" class="menu-bg" @click="s.menu := false"></div>
      <div v-if="s.menu" class="menu" @click="s.menu := false">
        <RouterLink to="/board">全体ボード</RouterLink>
        <RouterLink v-if="hasPortals" to="/help">問い合わせ窓口</RouterLink>
        <RouterLink v-if="hasPortals" to="/help/search">問い合わせの検索</RouterLink>
        <RouterLink v-if="agentUi" to="/search">タスクの検索</RouterLink>
        <RouterLink v-if="agentUi" to="/worklogs">作業時間の一覧</RouterLink>
        <RouterLink to="/notifications">通知</RouterLink>
        <RouterLink to="/settings">個人設定・APIキー</RouterLink>
        <RouterLink v-if="Store.isAdmin" to="/admin">管理</RouterLink>
        <AccountSwitcher />
        <a href="#" @click.prevent="logout()">ログアウト</a>
      </div>
    </div>
  </header>
  <ScmAlertBar />
  <main>
    <RouterComponent v-if="s.ready" :routes="routes" />
  </main>
  <CreateTaskDialog />
  <TransferDialog />
  <DialogHost />
  <CardMenuHost />
  <ToastHost />
</template>

<style scoped>
.top { position: sticky; top: 0; z-index: 100; height: var(--header); display: flex; align-items: center; gap: .6rem; padding: 0 .9rem;
  background: var(--bg); border-bottom: 1px solid var(--line); }
.brand { font-weight: 800; font-size: 1.15rem; color: var(--accent); letter-spacing: .02em; display: inline-flex; align-items: center; gap: .4rem;
  white-space: nowrap; }
.brand img { display: block; border-radius: 7px; width: auto; max-width: 120px; }
/* プロジェクトの切り替え（オートコンプリート） */
.psel { width: 16rem; max-width: 45vw; flex: 0 1 auto; }
.spacer { flex: 1; }
.nav-link { flex: none; border-radius: 7px; }
.nav-link a { display: inline-flex; align-items: center; gap: .3rem; padding: .25rem .55rem; color: var(--fg); white-space: nowrap;
  font-size: .92rem; text-decoration: none; }
.nav-link.active a { color: var(--accent); font-weight: 600; }
.nav-link:hover { background: var(--hover); }
.nav-link.active { background: var(--hover); }
.nav-icon { font-size: 1.05rem; line-height: 1; }
.search input { width: 300px; }
.icon { display: inline-block; font-size: 1.1rem; padding: .2rem .4rem; border-radius: 7px; color: var(--fg); position: relative; line-height: 1.2; }
.icon:hover { background: var(--hover); }
.dot { position: absolute; top: -2px; right: -4px; background: var(--danger); color: var(--on-accent); border-radius: 999px; font-size: .62rem; padding: 0 .35rem; line-height: 1.4; }
.me { position: relative; }
.menu { position: absolute; right: 0; top: 2.4rem; background: var(--bg); border: 1px solid var(--line); border-radius: 9px; box-shadow: var(--shadow);
  min-width: 200px; padding: .3rem; display: flex; flex-direction: column; z-index: 200; }
.menu-bg { position: fixed; inset: 0; z-index: 199; }
/* スマホ: ヘッダーを画面の幅に収める（ロゴは絵だけ・プロジェクトの選択は残りの幅・余白を詰める） */
@media (max-width: 720px) {
  .top { gap: .25rem; padding: 0 .5rem; }
  .brand-name { display: none; }
  .psel { flex: 1 1 auto; width: auto; max-width: none; min-width: 0; margin-left: .2rem; }
  .spacer { display: none; }
  .icon { padding: .2rem .3rem; }
  .nav-link a { padding: .2rem .35rem; }
  .me-btn { padding: .2rem .3rem; }
}
</style>
