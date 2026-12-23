<script lang="scala">
import skea.web.*
import io.circe.syntax.*
import skea.shared.*
import skea.web.parts.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

// メンバーと権限（ユーザーごと・IdP のグループごと）.
// admin: 管理画面から開いたプロジェクト（自分がメンバーでなくてもよい）. 無ければ、いま開いているプロジェクトの設定
case class Props(admin: Option[AdminProjectDto] = None)

case class State(members: RV[List[MemberDto]] = RV(Nil),
                 groups: RV[List[GroupRoleDto]] = RV(Nil),
                 q: RV[String] = RV(""),
                 candidates: RV[List[UserBrief]] = RV(Nil),
                 role: RV[String] = RV(Roles.Edit),
                 group: RV[String] = RV(""),
                 groupRole: RV[String] = RV(Roles.View))

def initState(p: Props) = State()

def base(p: Props): String = p.admin.fold(s"/api/projects/${Store.pid}")(a => s"/api/admin/projects/${a.id}")

def canEdit(p: Props): Boolean = p.admin.isDefined || Store.isProjectAdmin.v

def helpdesk(p: Props): Boolean = p.admin.fold(Store.meta.v.exists(_.project.helpdesk))(_.helpdesk)

/** 変えた後の読み直し（管理画面からでも、自分に見えるプロジェクトが変わることがある）. */
def changed(s: State, p: Props): Unit = {
  load(s, p)
  if (p.admin.isDefined) Store.loadProjects() else Store.reloadMeta()
}

def load(s: State, p: Props): Unit = {
  Api.get[List[MemberDto]](s"${base(p)}/members").foreach(s.members := _)
  Api.get[List[GroupRoleDto]](s"${base(p)}/groups").foreach(s.groups := _)
}

def mounted(s: State, p: Props): Unit = load(s, p)

def search(s: State): Unit = if (s.q.v.trim.nonEmpty) Api.users(s.q.v.trim).foreach(s.candidates := _)

/** 管理画面から: 自分を加えると、通常の画面でも見えるようになる. */
def meMissing(s: State, p: Props): Boolean = p.admin.isDefined && !s.members.v.exists(m => Store.myId.contains(m.user.id))

def addMe(s: State, p: Props): Unit = Store.myId.foreach(id =>
  Toasts.report(Api.putUnit(s"${base(p)}/members", SetMemberReq(id, s.role.v).asJson))(_ => changed(s, p))
)

def add(s: State, p: Props, u: UserBrief): Unit =
  Toasts.report(Api.putUnit(s"${base(p)}/members", SetMemberReq(u.id, s.role.v).asJson)) { _ =>
    s.candidates := Nil; s.q := ""; changed(s, p)
  }

def setRole(s: State, p: Props, m: MemberDto, role: String): Unit =
  Toasts.report(Api.putUnit(s"${base(p)}/members", SetMemberReq(m.user.id, role).asJson)) { _ => changed(s, p) }

def remove(s: State, p: Props, m: MemberDto): Unit =
  Dialog.confirm(s"${m.user.name} さんをメンバーから外しますか？") {
    Toasts.report(Api.delete(s"${base(p)}/members/${m.user.id}")) { _ => changed(s, p) }
  }

def addGroup(s: State, p: Props): Unit = if (s.group.v.trim.nonEmpty)
  Toasts.report(Api.putUnit(s"${base(p)}/groups", SetGroupRoleReq(s.group.v.trim, s.groupRole.v).asJson)) { _ => s.group := ""; changed(s, p) }

def removeGroup(s: State, p: Props, g: GroupRoleDto): Unit = Toasts.report(Api.delete(s"${base(p)}/groups/${g.groupId}"))(_ => changed(s, p))

/** ヘルプデスクのプロジェクトでは、問い合わせする"ユーザ"も選べる. */
def roleOpts(p: Props): List[Opt] =
  (if (helpdesk(p)) Roles.withRequester else Roles.all).map(r => Opt(r, Roles.label(r)))
</script>

<template>
  <section>
    <h2>メンバーと権限</h2>
    <p class="muted small">閲覧: 見るだけ ／ 編集: タスク・コメント・スプリントの操作 ／ 管理: このプロジェクトの設定・メンバー。メンバーでない人には、システム管理者にも見えません。</p>
    <p v-if="helpdesk(props)" class="muted small">ヘルプデスク: 「ユーザ（問い合わせ）」は窓口の簡素な画面だけを使い、自分の問い合わせと共有されたタスクだけが見えます。閲覧以上の人が回答するエージェントです。</p>
    <form v-if="canEdit(props)" class="row find" @submit.prevent="search(s)">
      <input type="search" v-model="s.q" placeholder="追加するユーザーを名前・メールで検索" class="q">
      <Combo :bind="Some(s.role)" :options="roleOpts(props)" />
      <button type="submit">検索</button>
      <button v-if="meMissing(s, props)" type="button" @click="addMe(s, props)">＋ 自分を加える</button>
    </form>
    <div v-if="s.candidates.mapC(_.nonEmpty)" class="cands">
      <button v-for="u in s.candidates" :key="u.id" class="small" @click="add(s, props, u)"><Avatar :user="Some(person(u))" :size="18" /> {{ u.name }} を追加</button>
    </div>
    <div class="table-wrap">
      <table class="list">
        <tbody>
          <tr v-for="m in s.members" :key="m.user.id">
            <td class="nowrap"><Avatar :user="Some(person(m.user))" :size="24" /> {{ m.user.name }}</td>
            <td class="role">
              <Combo :options="roleOpts(props)" :value="m.role" :small="true" :disabled="!canEdit(props)" :onChange="v => setRole(s, props, m, v)" />
            </td>
            <td><button v-if="canEdit(props)" class="ghost small" @click="remove(s, props, m)">外す</button></td>
          </tr>
        </tbody>
      </table>
    </div>
    <h3>グループの権限</h3>
    <p class="muted small">IdP のグループ（ID トークンの groups）に入っている人にまとめて権限を付けます。</p>
    <div v-if="s.groups.mapC(_.nonEmpty)" class="groups">
      <div v-for="g in s.groups" :key="g.groupId" class="row">
        <b>{{ g.groupName }}</b><span>{{ Roles.label(g.role) }}</span><button v-if="canEdit(props)" class="ghost small" @click="removeGroup(s, props, g)">外す</button>
      </div>
    </div>
    <form v-if="canEdit(props)" class="row group-add" @submit.prevent="addGroup(s, props)">
      <input type="text" v-model="s.group" placeholder="グループ名">
      <Combo :bind="Some(s.groupRole)" :options="roleOpts(props)" />
      <button type="submit">追加</button>
    </form>
  </section>
</template>

<style scoped>
/* 検索の欄は狭い画面では 1 行を使い、権限と検索のボタンはその下に並べる */
.find .q { flex: 1 1 16rem; min-width: 0; }
.cands { display: flex; flex-wrap: wrap; gap: .4rem; margin: .6rem 0; }
.table-wrap { margin: 1rem 0; }
/* 狭い画面でも「外す」までが収まるように、権限の欄を縮める */
@media (max-width: 560px) { td.role { max-width: 7rem; } td.role > * { width: 6.5rem; min-width: 0; } }
.groups { display: flex; flex-direction: column; gap: .5rem; margin: .8rem 0 1.2rem; }
.group-add { margin-top: .8rem; }
</style>
