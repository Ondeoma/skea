<script lang="scala">
import skea.web.*
import io.circe.syntax.*
import skea.shared.*

import java.util.UUID
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

// 管理画面の「リポジトリ連携」: 全プロジェクト共通の接続と、プロジェクトごとの使い方
case class State(projects: RV[List[AdminScmProjectDto]] = RV(Nil),
                 picked: RV[Set[UUID]] = RV(Set.empty),
                 editing: RV[Option[AdminScmProjectDto]] = RV(None),
                 keys: RV[String] = RV(""),
                 q: RV[String] = RV(""))

def initState() = State()

def load(s: State): Unit = Api.get[AdminScmDto]("/api/admin/scm").foreach(d => s.projects := d.projects)
def mounted(s: State): Unit = load(s)

def pick(s: State, id: UUID): Unit = s.picked := (if (s.picked.v(id)) s.picked.v - id else s.picked.v + id)
def picked(s: State, id: UUID) = s.picked.mapC(_.contains(id))
def shown(s: State) = computed {
  val q = s.q.v.trim.toLowerCase
  s.projects.v.filter(p => q.isEmpty || (p.key :: p.name :: p.keys).exists(_.toLowerCase.contains(q)))
}
def allPicked(s: State) = computed { shown(s).v.nonEmpty && shown(s).v.forall(p => s.picked.v(p.projectId)) }
def pickAll(s: State): Unit = s.picked := (if (allPicked(s).v) Set.empty else shown(s).v.map(_.projectId).toSet)

def save(s: State, ids: List[UUID], u: ScmUsage): Unit =
  Toasts.report(Api.putUnit("/api/admin/scm/projects", ids.map(ProjectScmReq(_, u)).asJson)) { _ =>
    Toasts.show(s"${ids.size} プロジェクトの使い方を変えました"); s.editing := None; s.picked := Set.empty; load(s)
  }

def edit(s: State, p: AdminScmProjectDto): Unit = { s.keys := p.keys.mkString(" "); s.editing := Some(p) }

def cleanKeys(s: State): Option[ScmKeys] = ScmKeys.clean(ScmKeys(ScmKeys.split(s.keys.v)))
/** 移行元のキーを保存できる（変わっていて、正しい）か. */
def keysChanged(s: State, p: AdminScmProjectDto) = computed { cleanKeys(s).exists(_.keys != p.keys) }
def saveKeys(s: State, p: AdminScmProjectDto): Unit = cleanKeys(s).foreach(k =>
  Toasts.report(Api.putUnit(s"/api/admin/scm/projects/${p.projectId}/keys", k.asJson)) { _ =>
    Toasts.show("移行元のキーを保存しました"); s.editing := None; load(s)
  }
)

def usageText(u: ScmUsage): String =
  ScmUsageEditor.label(u.mode) + (if (u.mode == ScmUsage.Selected) s"（${u.repos.mkString("、")}）" else "")
</script>

<template>
  <div>
    <p class="muted small">ここでつないだリポジトリは、すべてのプロジェクトで使われます。コミットメッセージ・プルリクエスト・ブランチ名のタスクIDから、そのタスクのプロジェクトに自動でリンクされます。
      「コミットのリンクにも使う」カスタムフィールドの値（移行元の Jira の課題キーなど）でも探しますが、下の「移行元のキー」に登録したプロジェクトだけが対象です。同じキーを複数のプロジェクトに登録すると、そのすべてにリンクします。</p>
    <RepoList :shared="true" :onChanged="_ => load(s)" />
    <h3>プロジェクトごとの使い方</h3>
    <div class="row">
      <input type="search" class="q" v-model="s.q" placeholder="キー・名前・移行元のキーで絞り込む">
      <span class="small muted">選んだ {{ s.picked.mapC(_.size.toString) }} プロジェクトを</span>
      <button class="small" :disabled="s.picked.mapC(_.isEmpty)" @click="save(s, s.picked.v.toList, ScmUsage.default)">使う</button>
      <button class="small" :disabled="s.picked.mapC(_.isEmpty)" @click="save(s, s.picked.v.toList, ScmUsage(ScmUsage.Off))">使わない</button>
    </div>
    <div class="table-wrap">
      <table class="list">
        <thead><tr><th><input type="checkbox" title="すべて選ぶ" :checked="allPicked(s)" @change="pickAll(s)"></th><th>キー</th><th>名前</th><th>共通の接続</th><th>移行元のキー</th><th>プロジェクトだけの連携</th><th></th></tr></thead>
        <tbody>
          <tr v-for="p in shown(s)" :key="p.projectId">
            <td><input type="checkbox" :title='p.key + " を選ぶ"' :checked="picked(s, p.projectId)" @change="pick(s, p.projectId)"></td>
            <td class="key">{{ p.key }}</td>
            <td><RouterLink v-if="p.visible" :to='"/p/" + p.key + "/settings/repos"'>{{ p.name }}</RouterLink><template v-else>{{ p.name }}</template></td>
            <td class="small usage-text">{{ usageText(p.usage) }}</td>
            <td class="small usage-text">{{ p.keys.mkString("、") }}</td>
            <td class="small">{{ if (p.ownRepos > 0) p.ownRepos.toString + " 件" else "" }}</td>
            <td><button class="small" @click="edit(s, p)">変更</button></td>
          </tr>
        </tbody>
      </table>
    </div>
    <Modal v-for="p in s.editing.mapC(_.toList)" :onClose="_ => s.editing := None">
      <h2>{{ p.name }}（{{ p.key }}）</h2>
      <p class="small">全プロジェクト共通の接続の使い方</p>
      <ScmUsageEditor :usage="p.usage" :onSave="u => save(s, List(p.projectId), u)" />
      <form class="keys" @submit.prevent="saveKeys(s, p)">
        <label class="field"><span>移行元のキー（空白・カンマ区切り）</span><input v-model="s.keys" placeholder="NEW OLD"></label>
        <p v-if="s.keys.mapC(_ => cleanKeys(s).isEmpty)" class="error small">NEW のように、英字で始まる英数字 2〜10 文字で書いてください（100 個まで）。</p>
        <p class="muted small">NEW を登録すると、「コミットのリンクにも使う」カスタムフィールドに NEW-123 と書いたタスクに、共通の接続のコミットなどがリンクされます。
          このプロジェクトのメンバーには、NEW-123 と書かれたコミットの文・作者・ブランチ名などが、リポジトリを見られない人にも見えます。すでにリンクしたものは、キーを外しても残ります。</p>
        <div><button type="submit" class="primary small" :disabled="keysChanged(s, p).mapC(!_)">保存</button></div>
      </form>
    </Modal>
  </div>
</template>

<style scoped>
h3 { margin: 1.4rem 0 .4rem; }
.q { width: 20rem; max-width: 100%; margin-bottom: .6rem; }
.keys { display: grid; gap: .5rem; margin-top: 1.2rem; }
.usage-text { overflow-wrap: anywhere; }
</style>
