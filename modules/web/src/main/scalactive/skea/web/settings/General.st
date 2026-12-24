<script lang="scala">
import skea.web.*
import skea.web.parts.*
import io.circe.syntax.*
import skea.shared.*

import java.util.UUID

// 一般: 名前・説明・リーダー・コメントを畳む数・自分のコメントの編集と削除
case class State(name: RV[String] = RV(""), desc: RV[String] = RV(""), lead: RV[String] = RV(""), fold: RV[String] = RV("5"),
                 commentEdit: RV[Boolean] = RV(true), commentDelete: RV[Boolean] = RV(true))

def initState() = Store.meta.v.fold(State())(m =>
  State(RV(m.project.name), RV(m.project.description), RV(m.project.lead.map(_.id.toString).getOrElse("")), RV(m.project.commentFold.toString),
    RV(m.project.commentEdit), RV(m.project.commentDelete)))

def pid = Store.meta.v.map(_.project.id)

def save(s: State): Unit = pid.foreach { p =>
  Toasts.report(Api.patchUnit(s"/api/projects/$p",
    UpdateProjectReq(Some(s.name.v), Some(s.desc.v), Option(s.lead.v).filter(_.nonEmpty).map(UUID.fromString), None,
      s.fold.v.trim.toIntOption.map(_.max(0)), Some(s.commentEdit.v), Some(s.commentDelete.v)).asJson)) { _ =>
    Toasts.show("保存しました")
    Store.loadProjects()
    Store.reloadMeta()
  }
}

def members = Store.meta.mapC(_.map(_.members.map(_.user)).getOrElse(Nil))
def whoLabel = Store.helpdesk.mapC(h => if (h) "エージェントのコメント" else "メンバーのコメント")
def key = Store.meta.mapC(_.map(_.project.key).getOrElse(""))
</script>

<template>
  <section>
    <h2>一般</h2>
    <form @submit.prevent="save(s)">
    <label class="field"><span>キー（変更できません）</span><input type="text" :value="key" disabled></label>
    <label class="field"><span>名前</span><input type="text" v-model="s.name"></label>
    <label class="field"><span>説明</span><textarea v-model="s.desc"></textarea></label>
    <div class="field"><span>リーダー</span><Combo :bind="Some(s.lead)" :live="Some(members.mapC(Opts.users))" clearLabel="なし" /></div>
    <p class="muted small">ヘルプデスクの窓口からの問い合わせは、リーダーが担当者になります（問い合わせる人は担当者を選べません）。</p>
    <label class="field fold"><span>コメントの省略</span>
      <span class="row"><input type="number" min="0" max="1000" step="1" v-model="s.fold"> 件を超えたら、古いコメントを畳む</span></label>
    <p class="muted small">タスクを開いたときは、最新のこの件数のコメントだけを出します（「古いコメントを表示」で全部を出せます）。0 なら畳みません。</p>
    <div class="field"><span>{{ whoLabel }}</span>
      <label class="check"><input type="checkbox" v-model="s.commentEdit"> 自分のコメントを編集できる</label>
      <label class="check"><input type="checkbox" v-model="s.commentDelete"> 自分のコメントを削除できる</label></div>
    <p class="muted small">プロジェクトの管理者は、この設定によらず、どのコメントも削除できます。<template v-if="Store.helpdesk">問い合わせするユーザの分は、「ヘルプデスク」の画面で設定します。</template></p>
    <div class="savebar"><button type="submit" class="primary">保存</button></div>
    </form>
  </section>
</template>

<style scoped>
.fold input { width: 6em; }
.check { display: flex; align-items: center; gap: .4rem; margin: .3rem 0; }
</style>
