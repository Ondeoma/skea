<script lang="scala">
import skea.web.*
import skea.web.parts.*
import org.scalajs.dom
import skea.shared.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js
import scala.util.{Failure, Success}

// ヘルプデスクの窓口（/help/KEY）: 新しい問い合わせと、自分に見える問い合わせの検索（parts/HelpSearchPanel）.
// ログインしていない人・まだ参加していない人には案内を出し、ゲスト登録を許可していれば OIDC でログインして参加できる.
case class Props(key: String)

case class State(portal: RV[Option[HelpPortalDto]] = RV(None),
                 missing: RV[Boolean] = RV(false),
                 asking: RV[Boolean] = RV(false),
                 title: RV[String] = RV(""),
                 editor: RV[Option[EditorHandle]] = RV(None),
                 act: ActionState,
                 shareOpts: RV[List[HelpShareItemDto]] = RV(Nil),
                 shareSel: RV[List[java.util.UUID]] = RV(Nil),
                 shareUserOpts: RV[List[HelpShareUserDto]] = RV(Nil),
                 shareUserSel: RV[List[java.util.UUID]] = RV(Nil),
                 // 共有先のグループ名に親（「全社 › 」など）を付けて出すか
                 showParent: RV[Boolean] = RV(false),
                 form: RV[List[CustomFieldDto]] = RV(Nil),
                 layout: RV[List[String]] = RV(FormLayout.helpStandard),
                 // フォームの項目の値. 画面の描き直しのきっかけにしない（入力のたびに入力欄が作り直されてフォーカスが外れるため）.
                 // 値は入力欄（FieldInput）自身が持っていて、ここは送信に使うだけ
                 values: scala.collection.mutable.Map[String, io.circe.Json] = scala.collection.mutable.Map.empty,
                 // 設定で窓口のフォームに出しているときの、優先度と希望の期日
                 priority: RV[String] = RV(""),
                 due: RV[String] = RV(""),
                 error: RV[String] = RV(""),
                 // 問い合わせの見せ方（一覧・カンバン. この端末に覚える）
                 view: RV[String] = RV(Prefs.get("help.view", "list")))

def initState() = State(act = useAction())

def load(s: State, props: Props): Unit =
  Api.portal(props.key).foreach {
    case None => s.missing := true
    case Some(p) =>
      s.portal := Some(p)
      pageTitle(p.name)
      if (p.role.isDefined) cleanUrl(props)
      // ログイン・登録して戻ってきたら、そのまま参加する
      else if (Store.me.v.isDefined && p.guestSignup && joinRequested) join(s, props)
  }

def joinRequested: Boolean = Router.queryParam("join").v.contains("1")

/** ログインの戻り先に付けた ?join=1 を外す（元の窓口の URL にする）. */
def cleanUrl(props: Props): Unit =
  if (joinRequested) dom.window.history.replaceState(null, "", s"/help/${props.key}")

def mounted(s: State, props: Props): Unit = {
  load(s, props)
}

/** ログイン（初めての人は IdP での登録）して、この窓口に戻ってくる. join なら戻ったときに参加する. */
def login(props: Props, join: Boolean): Unit =
  dom.window.location.href = "/auth/login?returnTo=" + js.URIUtils.encodeURIComponent(s"/help/${props.key}" + (if (join) "?join=1" else ""))

def join(s: State, props: Props): Unit =
  Api.joinPortal(props.key).onComplete {
    case Success(p) =>
      s.portal := Some(p)
      cleanUrl(props)
      Store.loadAll()
      Toasts.show("窓口に登録しました")
    case Failure(e) =>
      cleanUrl(props)
      s.error := e.getMessage
  }

def submit(s: State): Unit = (s.portal.v, s.editor.v) match {
  case (Some(p), Some(ed)) if s.title.v.trim.nonEmpty && !s.act.busy.v =>
    val desc = if (ed.isEmpty()) None else Some(Editor.fromJs(ed.getJSON()))
    s.act.run(Api.createRequest(p.projectId, HelpRequestReq(s.title.v.trim, desc, groupIds = Option(s.shareSel.v).filter(_.nonEmpty), userIds = Option(s.shareUserSel.v).filter(_.nonEmpty), fields = Option(s.values.toMap).filter(_.nonEmpty),
      priority = Option(s.priority.v).filter(_.nonEmpty), dueDate = Option(s.due.v).filter(_.nonEmpty)))).onComplete {
      case Success(t) =>
        s.asking := false
        s.title := ""
        s.shareSel := Nil
        s.shareUserSel := Nil
        s.values.clear()
        s.priority := ""
        s.due := ""
        Toasts.show(s"${t.key} で受け付けました")
        Router.go(s"/help/t/${t.key}")
      case Failure(e) =>
        Toasts.error(e)
    }
  case (_, _) if s.title.v.trim.isEmpty => Toasts.show("件名を入力してください", error = true)
  case _ => ()
}

/** 問い合わせの入力欄を開く（共有できるグループと、同じグループの人を読む）. */
def ask(s: State): Unit = {
  s.values.clear()
  s.asking := true
  s.portal.v.foreach { p =>
    Api.get[List[HelpShareItemDto]](s"/api/help/projects/${p.projectId}/share-options").foreach(s.shareOpts := _)
    Api.get[List[HelpShareUserDto]](s"/api/help/projects/${p.projectId}/share-user-options").foreach(s.shareUserOpts := _)
    Api.get[List[CustomFieldDto]](s"/api/help/projects/${p.projectId}/form").foreach(s.form := _)
    Api.get[List[String]](s"/api/help/projects/${p.projectId}/form-layout").foreach(s.layout := _)
  }
}

/** フォームの項目の値（空なら消す）. */
/** その項目のカスタムフィールド（窓口のフォームに出すもの）. */
def formField(s: State, k: String) =
  s.form.mapC(l => FormLayout.fieldId(k).toList.flatMap(id => l.find(_.id == id)))

def setValue(s: State, f: CustomFieldDto, v: io.circe.Json): Unit =
  if (v.isNull) s.values -= f.id.toString else s.values(f.id.toString) = v

def toggleShare(s: State, id: java.util.UUID): Unit =
  s.shareSel := (if (s.shareSel.v.contains(id)) s.shareSel.v.filterNot(_ == id) else s.shareSel.v :+ id)
def shareClass(s: State, id: java.util.UUID) = s.shareSel.mapC(l => if (l.contains(id)) "chip active" else "chip")
def toggleShareUser(s: State, id: java.util.UUID): Unit =
  s.shareUserSel := (if (s.shareUserSel.v.contains(id)) s.shareUserSel.v.filterNot(_ == id) else s.shareUserSel.v :+ id)
def shareUserClass(s: State, id: java.util.UUID) = s.shareUserSel.mapC(l => if (l.contains(id)) "chip active" else "chip")
/** 共有先のグループの名前（親を出さないときは、階層のいちばん下の名前だけ）. */
def groupName(s: State, o: HelpShareItemDto) = s.showParent.mapC(p => if (p) o.name else o.name.split(" › ").last)

/** 親のあるグループが候補にあるか（なければ「親を表示」は出さない）. */
def hasParents(s: State) = s.shareOpts.mapC(_.exists(_.name.contains(" › ")))

def canShareAny(s: State) = computed { s.shareOpts.v.nonEmpty || s.shareUserOpts.v.nonEmpty }

def member(s: State) = s.portal.mapC(_.exists(_.role.isDefined))
def guest(s: State) = s.portal.mapC(_.exists(p => p.role.isEmpty))
def loggedIn = Store.me.mapC(_.isDefined)
def agent(s: State) = s.portal.mapC(_.exists(_.role.exists(r => Roles.rank(r) >= 1)))
def name(s: State) = s.portal.mapC(_.map(_.name).getOrElse(""))
def setView(s: State, v: String): Unit = { s.view := v; Prefs.set("help.view", v) }
def viewClass(s: State, v: String) = s.view.mapC(x => if (x == v) "chip active" else "chip")
def isBoard(s: State) = s.view.mapC(_ == "board")
/** カンバンのときは画面の幅を広げる. */
def pageClass(s: State) = s.view.mapC(v => if (v == "board") "page help" else "page narrow help")
def desc(s: State) = s.portal.mapC(_.map(_.description).getOrElse(""))
</script>

<template>
  <div :class="pageClass(s)">
    <!-- ゲスト登録を許可していない窓口は、ログインするまで名前も出さない（ログインすれば参加している人は使える） -->
    <div v-if="computed { s.missing.v && !loggedIn.v }" class="card welcome">
      <p>この窓口を使うにはログインしてください。</p>
      <button class="primary" @click="login(props, false)">ログイン</button>
    </div>
    <p v-if="computed { s.missing.v && loggedIn.v }" class="muted">窓口が見つかりません。URL を確かめるか、窓口の担当者に参加を依頼してください。</p>

    <template v-if="s.portal.mapC(_.isDefined)">
      <h1>{{ name(s) }}</h1>
      <p v-if="desc(s).mapC(_.nonEmpty)" class="muted pre">{{ desc(s) }}</p>

      <!-- まだ参加していない（ゲスト登録） -->
      <div v-if="guest(s)" class="card welcome">
        <p v-if="loggedIn.mapC(!_)">この窓口から問い合わせるには、ログインしてください。初めての方は、ログインの画面から登録できます。ログインしたあとは、この画面に戻ります。</p>
        <p v-if="loggedIn">この窓口から問い合わせるには、登録してください。</p>
        <button v-if="loggedIn.mapC(!_)" class="primary" @click="login(props, true)">ログイン・新規登録</button>
        <button v-if="loggedIn" class="primary" @click="join(s, props)">この窓口に登録する</button>
        <p v-if="s.error.mapC(_.nonEmpty)" class="error">{{ s.error }}</p>
      </div>

      <template v-if="member(s)">
        <p v-if="agent(s)" class="muted small">エージェントとして表示しています（問い合わせした人と同じ画面です）。<RouterLink :to='"/p/" + props.key + "/board"'>ボードへ →</RouterLink></p>
        <div v-if="s.asking.mapC(!_)" class="row">
          <button class="primary" @click="ask(s)">＋ 新しい問い合わせ</button>
        </div>
        <form v-if="s.asking" class="card ask" @submit.prevent="submit(s)">
          <h2>新しい問い合わせ</h2>
          <template v-for="k in s.layout" :key="k">
            <label v-if='k == "title"' class="field"><span>件名</span><input type="text" v-model="s.title" placeholder="例: ログインできません" v-focus></label>
            <div v-else-if='k == "description"' class="field"><span>内容</span>
              <RichEditor placeholder="状況をできるだけ詳しく書いてください（画像・ファイルはドロップか貼り付けで添付できます）"
                :uploadUrl='s.portal.v.map(p => "/api/help/projects/" + p.projectId + "/uploads")'
                :mentionUrl='s.portal.v.map(p => "/api/help/projects/" + p.projectId + "/mention-options")' :onReady="h => s.editor := Some(h)" :onSubmit="_ => submit(s)" />
            </div>
            <div v-else-if='k == "priority"' class="field"><span>優先度</span>
              <Combo :bind="Some(s.priority)" :options="Opts.priorities" clearLabel="指定しない" />
            </div>
            <label v-else-if='k == "due"' class="field"><span>希望の期日</span><input type="date" v-model="s.due" class="date"></label>
            <template v-else>
              <div v-for="f in formField(s, k)" :key="f.id" class="field">
                <span>{{ f.name }}<b v-if="f.required" class="req"> *</b></span>
                <FieldInput :field="f" :value="None" :live="true" :onChange="v => setValue(s, f, v)" />
                <span v-if="f.helpHint.nonEmpty" class="muted small hint">{{ f.helpHint }}</span>
              </div>
            </template>
          </template>
          <div v-if="canShareAny(s)" class="field">
            <div class="row"><span class="grow">共有先（任意。選んだグループや人もこの問い合わせを見られ、更新の通知が届きます）</span>
              <label v-if="hasParents(s)" class="small"><input type="checkbox" v-model="s.showParent"> 親を表示</label></div>
            <div class="chips">
              <button v-for="o in s.shareOpts" :key="o.groupId" type="button" :class="shareClass(s, o.groupId)" @click="toggleShare(s, o.groupId)" :title="o.name">👥 {{ groupName(s, o) }}</button>
              <button v-for="u in s.shareUserOpts" :key="u.userId" type="button" :class="shareUserClass(s, u.userId)" @click="toggleShareUser(s, u.userId)">👤 {{ u.name }}</button>
            </div>
          </div>
          <div class="row actions"><span class="grow"></span>
            <button type="button" @click="s.asking := false">キャンセル</button>
            <button type="submit" class="primary" :disabled="s.act.busy">送信する</button>
          </div>
        </form>

        <div class="row views">
          <button type="button" :class='viewClass(s, "list")' @click='setView(s, "list")'>☰ 一覧</button>
          <button type="button" :class='viewClass(s, "board")' @click='setView(s, "board")'>▦ カンバン</button>
        </div>
        <template v-for="p in s.portal.mapC(_.toList)">
          <HelpBoard v-if="isBoard(s)" :projectId="p.projectId" />
          <HelpSearchPanel v-else :projectId="Some(p.projectId)" :projectKey="p.key" />
        </template>
      </template>
    </template>
  </div>
</template>

<style scoped>
.help h1 { margin-bottom: .3rem; }
.ask .date { max-width: 12rem; }
.pre { white-space: pre-wrap; }
.welcome { padding: 1.2rem; margin: 1rem 0; }
.ask { padding: 1rem; margin: 1rem 0; }
.actions { margin-top: .6rem; gap: .5rem; }
.chips { display: flex; flex-wrap: wrap; gap: .35rem; }
.req { color: var(--danger); }
.views { gap: .35rem; margin: 1rem 0 .6rem; }
.hint { margin-top: .15rem; }
</style>
