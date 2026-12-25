<script lang="scala">
import skea.web.*
import io.circe.syntax.*
import skea.shared.*
import skea.web.parts.*
import skea.web.settings.Members

import java.util.UUID
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import org.scalajs.dom
import scala.util.{Failure, Success}

// 管理（システム管理者）: ユーザー・エージェント専用アカウント・プロジェクト・共通のリポジトリ連携・監査ログ
case class State(tab: RV[String] = RV("users"),
                 users: RV[List[UserDto]] = RV(Nil),
                 q: RV[String] = RV(""),
                 projects: RV[List[AdminProjectDto]] = RV(Nil),
                 // プロジェクトの絞り込みと、メンバーを設定しているプロジェクト
                 pq: RV[String] = RV(""),
                 hiddenOnly: RV[Boolean] = RV(false),
                 membersOf: RV[Option[AdminProjectDto]] = RV(None),
                 creatingProject: RV[Boolean] = RV(false),
                 audit: RV[List[AuditDto]] = RV(Nil),
                 agents: RV[List[AgentAccountDto]] = RV(Nil),
                 agentName: RV[String] = RV(""),
                 keyFor: RV[Option[UUID]] = RV(None),
                 keyName: RV[String] = RV("skakapo"),
                 keyScopes: RV[List[String]] = RV(List("read", "write")),
                 keyDays: RV[String] = RV(""),
                 created: RV[Option[String]] = RV(None),
                 error: RV[String] = RV(""),
                 // ユーザーの絞り込み（all・admin・disabled・revoked）と、監査ログの絞り込みの文字
                 ufilter: RV[String] = RV("all"),
                 // ユーザーの一覧に出す数（多いと描くのが重いので、100 人ずつ足す）
                 ulimit: RV[Int] = RV(100),
                 aq: RV[String] = RV(""))

/** タブ（URL の ?tab= に残す. 読み込み直しても同じタブを開く）. */
val tabs = List("users" -> "ユーザー", "agents" -> "エージェント", "projects" -> "プロジェクト", "scm" -> "リポジトリ連携", "audit" -> "監査ログ")

def initState() =
  State(tab = RV(Option(new dom.URL(dom.window.location.href).searchParams.get("tab")).filter(t => tabs.exists(_._1 == t)).getOrElse("users")))

def setTab(s: State, v: String): Unit = {
  s.tab := v
  dom.window.history.replaceState(null, "", if (v == "users") "/admin" else "/admin?tab=" + v)
}

/** タブの件数（監査ログは出さない）. */
def tabCount(s: State, v: String) = computed {
  v match {
    case "users" => s.users.v.size.toString
    case "agents" => s.agents.v.size.toString
    case "projects" => s.projects.v.size.toString
    case _ => ""
  }
}

// ---------------------------------------------------------------- ユーザー

val userFilters = List("all" -> "すべて", "admin" -> "管理者", "disabled" -> "無効", "revoked" -> "IdP で停止中")

private def matches(f: String, u: UserDto): Boolean = f match {
  case "admin" => u.isAdmin
  case "disabled" => u.disabled
  case "revoked" => u.idpRevoked
  case _ => true
}
def filtered(s: State) = computed { s.users.v.filter(u => matches(s.ufilter.v, u)) }
def shownUsers(s: State) = computed { filtered(s).v.take(s.ulimit.v) }
def moreUsers(s: State) = computed { math.max(0, filtered(s).v.size - s.ulimit.v) }
def pickFilter(s: State, f: String): Unit = { s.ufilter := f; s.ulimit := 100 }
def filterCount(s: State, f: String) = computed { s.users.v.count(u => matches(f, u)) }
def filterClass(s: State, f: String) = s.ufilter.mapC(x => if (x == f) "chip active" else "chip")

/** 管理者の切り替え（確かめてから. やめたらチェックを戻す）. */
def toggleAdmin(s: State, u: UserDto, e: dom.Event): Unit = {
  val box = e.target.asInstanceOf[dom.html.Input]
  val on = box.checked
  val msg =
    if (on) s"「${u.name}」をシステム管理者にしますか？この管理画面（ユーザー・すべてのプロジェクトのメンバーなど）を使えるようになります。"
    else s"「${u.name}」をシステム管理者から外しますか？"
  Dialog.confirm(msg, if (on) "管理者にする" else "外す", danger = on, onCancel = () => box.checked = !on)(setUser(s, u, Some(on), None))
}

/** 無効の切り替え（無効にするときは確かめてから）. */
def toggleDisabled(s: State, u: UserDto, e: dom.Event): Unit = {
  val box = e.target.asInstanceOf[dom.html.Input]
  val on = box.checked
  if (on) Dialog.confirm(s"「${u.name}」を無効にしますか？ログインできなくなります（有効に戻すと、またログインできます）。", "無効にする", onCancel = () => box.checked = false) {
    setUser(s, u, None, Some(true))
  }
  else setUser(s, u, None, Some(false))
}

// ---------------------------------------------------------------- 監査ログ

def shownAudit(s: State) = computed {
  val q = s.aq.v.trim.toLowerCase
  if (q.isEmpty) s.audit.v
  else s.audit.v.filter(a => (a.action + " " + a.actor.map(_.name).getOrElse("") + " " + a.via + " " + a.detail.noSpaces).toLowerCase.contains(q))
}

def load(s: State): Unit = {
  Api.get[List[UserDto]]("/api/admin/users" + Api.query("q" -> Some(s.q.v))).foreach(s.users := _)
  Api.get[List[AdminProjectDto]]("/api/admin/projects").foreach(s.projects := _)
  Api.get[List[AuditDto]]("/api/admin/audit?limit=200").foreach(s.audit := _)
  loadAgents(s)
}

/** 管理画面で作ったプロジェクトを一覧に足す. */
def projectCreated(s: State, p: ProjectDto): Unit = {
  Toasts.show(s"${p.key} を作りました")
  load(s)
}

// ---------------------------------------------------------------- エージェント専用アカウント

def loadAgents(s: State): Unit = Api.get[List[AgentAccountDto]]("/api/admin/agents").foreach(s.agents := _)

def createAgent(s: State): Unit =
  Toasts.report(Api.post[AgentAccountDto]("/api/admin/agents", CreateAgentReq(s.agentName.v).asJson)) { a =>
    s.agentName := ""; loadAgents(s); openKeyForm(s, a.id)
  }

def renameAgent(s: State, a: AgentAccountDto): Unit = Dialog.prompt("エージェント専用アカウントの名前", a.name, "変更") { n =>
  Toasts.report(Api.patchUnit(s"/api/admin/agents/${a.id}", UpdateAgentReq(Some(n), None).asJson))(_ => loadAgents(s))
}

def setAgentDisabled(s: State, a: AgentAccountDto, on: Boolean): Unit = {
  def run(): Unit = Toasts.report(Api.patchUnit(s"/api/admin/agents/${a.id}", UpdateAgentReq(None, Some(on)).asJson))(_ => loadAgents(s))
  if (on) Dialog.confirm(s"「${a.name}」を無効にしますか？このアカウントのキーはすべて使えなくなります（有効に戻すと再び使えます）。", "無効にする")(run())
  else run()
}

def openKeyForm(s: State, id: UUID): Unit = { s.keyFor := Some(id); s.created := None; s.error := "" }

def issueKey(s: State, a: AgentAccountDto): Unit = {
  s.error := ""
  Api.post[CreatedApiKeyDto](s"/api/admin/agents/${a.id}/keys", CreateApiKeyReq(s.keyName.v, s.keyScopes.v, None, s.keyDays.v.toIntOption).asJson).onComplete {
    case Success(r) => s.created := Some(r.key); s.keyFor := None; loadAgents(s)
    case Failure(e) => s.error := e.getMessage
  }
}

def revokeKey(s: State, a: AgentAccountDto, k: AgentKeyDto): Unit =
  Dialog.confirm(s"「${a.name}」のキー「${k.name}（${k.prefix}…）」を失効させますか？このキーを使っているエージェントは使えなくなります。", "失効させる") {
    Toasts.report(Api.delete(s"/api/admin/agents/${a.id}/keys/${k.id}"))(_ => loadAgents(s))
  }

def keyFormOpen(s: State, a: AgentAccountDto) = s.keyFor.mapC(_.contains(a.id))
def keyState(k: AgentKeyDto): String = if (k.revoked) "失効" else k.expiresAt.map(e => "期限 " + Fmt.dateTime(e).take(10)).getOrElse("無期限")

def mounted(s: State): Unit = { pageTitle("管理"); load(s) }

def setUser(s: State, u: UserDto, admin: Option[Boolean], disabled: Option[Boolean]): Unit =
  Toasts.report(Api.patchUnit(s"/api/admin/users/${u.id}", UpdateUserReq(admin, disabled).asJson))(_ => load(s))

def archive(s: State, p: AdminProjectDto, on: Boolean): Unit =
  Toasts.report(Api.patchUnit(s"/api/admin/projects/${p.id}", ArchiveProjectReq(on).asJson)) { _ => load(s); Store.loadProjects() }

def shownProjects(s: State) = computed {
  val q = s.pq.v.trim.toLowerCase
  s.projects.v.filter(p =>
    (!s.hiddenOnly.v || !p.visible) && (q.isEmpty || (p.key + " " + p.name + " " + p.lead.map(_.name).getOrElse("")).toLowerCase.contains(q))
  )
}

def closeMembers(s: State): Unit = { s.membersOf := None; load(s) }

def remove(s: State, p: AdminProjectDto): Unit = {
  Dialog.prompt(s"プロジェクト「${p.name}」とすべてのタスクを完全に削除します。元に戻せません。\n確認のためキー（${p.key}）を入力してください。", "", "完全に削除する") { k =>
    if (k.trim.toUpperCase == p.key) Toasts.report(Api.delete(s"/api/projects/${p.id}")) { _ => load(s); Store.loadProjects() }
    else Toasts.show("キーが一致しないため削除しませんでした", error = true)
  }
}

def tab(s: State, v: String) = s.tab.mapC(x => if (x == v) "active" else "")
def isTab(s: State, v: String) = s.tab.mapC(_ == v)
def me(u: UserDto): Boolean = Store.myId.contains(u.id)
</script>

<template>
  <div class="page">
    <h1>管理</h1>
    <nav class="tabs">
      <button v-for="t in tabs" :class="tab(s, t._1)" @click="setTab(s, t._1)">{{ t._2 }}<span v-if="tabCount(s, t._1).mapC(_.nonEmpty)" class="count">{{ tabCount(s, t._1) }}</span></button>
    </nav>
    <div v-if='isTab(s, "users")'>
      <div class="toolbar">
        <form class="row search" @submit.prevent="load(s)"><input type="search" v-model="s.q" placeholder="名前・メールで検索"><button type="submit">検索</button></form>
        <div class="chips">
          <button v-for="f in userFilters" :class="filterClass(s, f._1)" @click="pickFilter(s, f._1)">{{ f._2 }} <span class="n">{{ filterCount(s, f._1) }}</span></button>
        </div>
      </div>
      <p class="muted small">ユーザーは初めてログインしたときに作られます。プロジェクトごとの権限は各プロジェクトの「設定 → メンバー」で設定します。
        IdP のグループ（ADMIN_GROUPS）に入っている人は、ここでの設定によらず管理者です。</p>
      <div class="table-wrap">
        <table class="list">
          <thead><tr><th>名前</th><th>メール</th><th>グループ</th><th>最終ログイン</th><th>管理者</th><th>無効</th></tr></thead>
          <tbody>
            <tr v-for="u in shownUsers(s)" :key="u.id">
              <td class="nowrap"><Avatar :user="Some(Person(u.id.toString, u.name, u.avatarUrl))" :size="22" /> {{ u.name }}</td>
              <td class="small">{{ u.email.getOrElse("") }}</td>
              <td class="small">{{ u.groups.mkString(", ") }}</td>
              <td class="small" :title='u.lastLoginAt.map(Fmt.dateTime).getOrElse("")'>{{ u.lastLoginAt.map(Fmt.ago).getOrElse("") }}</td>
              <td><input type="checkbox" :checked="u.isAdmin" :disabled="me(u)" :title='if (me(u)) "自分の管理者の権限は外せません" else "システム管理者"' @change="toggleAdmin(s, u, event)"></td>
              <td><input type="checkbox" :checked="u.disabled" :disabled="me(u)" @change="toggleDisabled(s, u, event)"> <span v-if="u.idpRevoked" class="badge" title="IdP（sruru）で使えなくなっています。IdP で戻すと自動で使えるようになります">IdP で停止中</span></td>
            </tr>
          </tbody>
        </table>
      </div>
      <p v-if="moreUsers(s).mapC(_ > 0)" class="more"><button @click="s.ulimit := s.ulimit.v + 100">さらに表示（残り {{ moreUsers(s) }} 人）</button></p>
    </div>
    <div v-if='isTab(s, "agents")'>
      <p class="muted small">エージェント専用アカウントは、外部の AI エージェント（skakapo など）が skea の MCP（<code>/mcp</code>）・REST API を使うための、ログインしないアカウントです。
        エージェントはこのアカウント自身の権限で動きます。見せたい・書き込ませたいプロジェクトの「設定 → メンバー」で、ふつうのユーザーと同じようにこのアカウントをメンバーに追加してください（管理者にはなれません）。
        エージェントが行った作成・変更・コメントは、このアカウントの名前で記録されます。</p>
      <form class="row" @submit.prevent="createAgent(s)">
        <input type="text" v-model="s.agentName" maxlength="60" placeholder="名前（例: skakapo）" class="grow">
        <button type="submit" class="primary">アカウントを作る</button>
      </form>
      <div v-if="s.created.mapC(_.isDefined)" class="created">
        <p><b>キーを発行しました。</b>この画面を閉じると二度と表示されません。skakapo の管理画面の「サービス」→ このサービス →「エージェント専用アカウント」に貼り付けてください。</p>
        <div class="row"><code class="grow keytext">{{ s.created.mapC(_.getOrElse("")) }}</code><button class="small" @click="Dom.copy(s.created.v.getOrElse(&quot;&quot;))">コピー</button></div>
        <button class="small" @click="s.created := None">閉じる</button>
      </div>
      <section v-for="a in s.agents" :key="a.id" class="panel agent">
        <div class="row">
          <b>{{ a.name }}</b>
          <span v-if="a.disabled" class="badge">無効</span>
          <span class="muted small">作成 {{ Fmt.dateTime(a.createdAt).take(10) }}</span>
          <span class="grow"></span>
          <button class="small" @click="renameAgent(s, a)">名前を変える</button>
          <button class="small" @click="setAgentDisabled(s, a, !a.disabled)">{{ if (a.disabled) "有効にする" else "無効にする" }}</button>
          <button v-if="!a.disabled" class="small primary" @click="openKeyForm(s, a.id)">キーを発行</button>
        </div>
        <form v-if="keyFormOpen(s, a)" class="keyform" @submit.prevent="issueKey(s, a)">
          <div class="row">
            <input type="text" v-model="s.keyName" placeholder="用途（例: skakapo）" class="grow">
            <Combo :bind="Some(s.keyDays)" :options='Opt.of(List("" -> "無期限", "30" -> "30日", "90" -> "90日", "365" -> "1年"))' />
          </div>
          <div class="row">
            <span class="small muted">スコープ:</span>
            <label class="small"><input type="checkbox" value="read" v-model="s.keyScopes"> 参照（read）</label>
            <label class="small"><input type="checkbox" value="write" v-model="s.keyScopes"> 作成・更新・削除（write）</label>
          </div>
          <p v-if="s.error.mapC(_.nonEmpty)" class="error">{{ s.error }}</p>
          <button type="submit" class="primary small">発行</button>
          <button type="button" class="small" @click="s.keyFor := None">やめる</button>
        </form>
        <div class="table-wrap">
          <table class="list">
            <thead><tr><th>用途</th><th>キー</th><th>スコープ</th><th>状態</th><th>最終使用</th><th></th></tr></thead>
            <tbody>
              <tr v-for="k in a.keys" :key="k.id" :class='if (k.revoked) "muted" else ""'>
                <td>{{ k.name }}</td><td><code>{{ k.prefix }}…</code></td><td>{{ k.scopes.mkString(", ") }}</td>
                <td class="small">{{ keyState(k) }}</td>
                <td class="small" :title='k.lastUsedAt.map(Fmt.dateTime).getOrElse("")'>{{ k.lastUsedAt.map(Fmt.ago).getOrElse("未使用") }}</td>
                <td><button v-if="!k.revoked" class="danger small" @click="revokeKey(s, a, k)">失効</button></td>
              </tr>
              <tr v-if="a.keys.isEmpty"><td colspan="6" class="muted">発行済みのキーはありません</td></tr>
            </tbody>
          </table>
        </div>
      </section>
      <p v-if="s.agents.mapC(_.isEmpty)" class="muted">エージェント専用アカウントはまだありません。</p>
    </div>
    <div v-if='isTab(s, "projects")'>
      <p class="muted small">自分がメンバーでないものも含めた、すべてのプロジェクトです。中身（タスク）は、メンバーになっているプロジェクトだけが見えます。
        必要なときは「メンバー」で自分を加えてください（変更は監査ログに残ります）。</p>
      <div class="toolbar">
        <input type="search" v-model="s.pq" placeholder="キー・名前・リーダーで絞り込み" class="grow">
        <label class="small"><input type="checkbox" v-model="s.hiddenOnly"> 自分に見えないものだけ</label>
        <button class="small" @click="s.creatingProject := true">＋ プロジェクトを作成</button></div>
      <CreateProjectDialog v-if="s.creatingProject" :onClose="_ => s.creatingProject := false" :onCreated="p => projectCreated(s, p)" />
      <div class="table-wrap">
        <table class="list">
          <thead><tr><th>キー</th><th>名前</th><th>リーダー</th><th>メンバー</th><th>ヘルプデスク</th><th>作成</th><th></th></tr></thead>
          <tbody>
            <tr v-for="p in shownProjects(s)" :key="p.id">
              <td class="key">{{ p.key }}</td>
              <td><RouterLink v-if="p.visible" :to='"/p/" + p.key + "/settings/general"'>{{ p.name }}</RouterLink><span v-else>{{ p.name }}</span>
                <span v-if="p.archived" class="badge">アーカイブ</span><span v-if="!p.visible" class="badge">自分には見えない</span><span v-if="!p.hasAdmin" class="badge">管理する人がいない</span></td>
              <td class="small">{{ p.lead.map(_.name).getOrElse("") }}</td>
              <td class="small nowrap">{{ p.people }}人{{ if (p.groups > 0) s"・${p.groups}グループ" else "" }}</td>
              <td class="small nowrap"><span v-if="p.helpdesk" class="badge">有効</span><span v-else class="muted">無効</span></td>
              <td class="small">{{ Fmt.dateTime(p.createdAt).take(10) }}</td>
              <td class="nowrap">
                <button class="small" @click="s.membersOf := Some(p)">メンバー</button>
                <button class="small" @click="archive(s, p, !p.archived)">{{ if (p.archived) "アーカイブを解除" else "アーカイブ" }}</button>
                <button class="danger small" @click="remove(s, p)">削除</button>
              </td>
            </tr>
          </tbody>
        </table>
      </div>
    </div>
    <Modal v-if="s.membersOf.mapC(_.isDefined)" :onClose="_ => closeMembers(s)">
      <h2>{{ s.membersOf.mapC(_.fold("")(p => p.key + " " + p.name)) }}</h2>
      <Members :admin="s.membersOf.v" />
      <div class="actions"><button type="button" @click="closeMembers(s)">閉じる</button></div>
    </Modal>
    <AdminScm v-if='isTab(s, "scm")' />
    <div v-if='isTab(s, "audit")'>
      <div class="toolbar"><input type="search" v-model="s.aq" placeholder="操作・操作者・詳細で絞り込み（直近 200 件）" class="grow"></div>
      <div class="table-wrap">
      <table class="list">
        <thead><tr><th>日時</th><th>操作者</th><th>経路</th><th>操作</th><th>対象</th><th>詳細</th></tr></thead>
        <tbody>
          <tr v-for="a in shownAudit(s)" :key="a.id">
            <td class="small nowrap">{{ Fmt.dateTime(a.at) }}</td>
            <td class="small nowrap">{{ a.actor.map(_.name).getOrElse("") }}</td>
            <td class="small">{{ a.via }}</td>
            <td class="nowrap"><code class="small">{{ a.action }}</code></td>
            <td class="small key">{{ a.target.getOrElse("").take(8) }}</td>
            <td class="small muted detail" :title="a.detail.spaces2">{{ a.detail.noSpaces.take(160) }}</td>
          </tr>
          <tr v-if="shownAudit(s).mapC(_.isEmpty)"><td colspan="6" class="muted">該当する記録はありません</td></tr>
        </tbody>
      </table>
      </div>
    </div>
  </div>
</template>

<style scoped>
.toolbar { display: flex; gap: .6rem 1rem; align-items: center; flex-wrap: wrap; margin-bottom: .8rem; }
.search { flex: 1 1 18rem; flex-wrap: nowrap; }
.search input { flex: 1; min-width: 0; }
.chips .n { opacity: .85; font-size: .75rem; margin-left: .15rem; }
.count { margin-left: .35rem; padding: 0 .45rem; border-radius: 999px; background: var(--hover); font-size: .72rem; color: var(--muted); }
.detail { max-width: 28rem; overflow-wrap: anywhere; }
.more { text-align: center; margin: .8rem 0; }
.agent { margin-top: 1rem; }
.keyform { margin: .6rem 0; }
.created { border: 1px solid var(--ok); border-radius: 8px; padding: .8rem 1rem; margin: 1rem 0; background: color-mix(in srgb, var(--ok) 8%, transparent); }
.keytext { background: var(--side); padding: .3rem .5rem; border-radius: 5px; word-break: break-all; font-size: .8rem; }
</style>
