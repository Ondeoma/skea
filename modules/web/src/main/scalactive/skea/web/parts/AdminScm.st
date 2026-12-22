<script lang="scala">
import skea.web.*
import io.circe.syntax.*
import skea.shared.*

import java.util.UUID
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

// 管理画面の「リポジトリ連携」: 全プロジェクト共通の接続と、プロジェクトごとの使い方
case class State(projects: RV[List[AdminScmProjectDto]] = RV(Nil),
                 picked: RV[Set[UUID]] = RV(Set.empty),
                 editing: RV[Option[AdminScmProjectDto]] = RV(None))

def initState() = State()

def load(s: State): Unit = Api.get[AdminScmDto]("/api/admin/scm").foreach(d => s.projects := d.projects)
def mounted(s: State): Unit = load(s)

def pick(s: State, id: UUID): Unit = s.picked := (if (s.picked.v(id)) s.picked.v - id else s.picked.v + id)
def picked(s: State, id: UUID) = s.picked.mapC(_.contains(id))
def allPicked(s: State) = computed { s.projects.v.nonEmpty && s.projects.v.forall(p => s.picked.v(p.projectId)) }
def pickAll(s: State): Unit = s.picked := (if (allPicked(s).v) Set.empty else s.projects.v.map(_.projectId).toSet)

def save(s: State, ids: List[UUID], u: ScmUsage): Unit =
  Toasts.report(Api.putUnit("/api/admin/scm/projects", ids.map(ProjectScmReq(_, u)).asJson)) { _ =>
    Toasts.show(s"${ids.size} プロジェクトの使い方を変えました"); s.editing := None; s.picked := Set.empty; load(s)
  }

def usageText(u: ScmUsage): String =
  ScmUsageEditor.label(u.mode) + (if (u.mode == ScmUsage.Selected) s"（${u.repos.mkString("、")}）" else "")
</script>

<template>
  <div>
    <p class="muted small">ここでつないだリポジトリは、すべてのプロジェクトで使われます。コミットメッセージ・プルリクエスト・ブランチ名のタスクIDから、そのタスクのプロジェクトに自動でリンクされます。
      「コミットのリンクにも使う」カスタムフィールドの値（移行元の Jira の課題キーなど）でも探し、複数のプロジェクトにあれば、そのすべてにリンクします。</p>
    <RepoList :shared="true" :onChanged="_ => load(s)" />
    <h3>プロジェクトごとの使い方</h3>
    <div class="row">
      <span class="small muted">選んだ {{ s.picked.mapC(_.size.toString) }} プロジェクトを</span>
      <button class="small" :disabled="s.picked.mapC(_.isEmpty)" @click="save(s, s.picked.v.toList, ScmUsage.default)">使う</button>
      <button class="small" :disabled="s.picked.mapC(_.isEmpty)" @click="save(s, s.picked.v.toList, ScmUsage(ScmUsage.Off))">使わない</button>
    </div>
    <div class="table-wrap">
      <table class="list">
        <thead><tr><th><input type="checkbox" title="すべて選ぶ" :checked="allPicked(s)" @change="pickAll(s)"></th><th>キー</th><th>名前</th><th>共通の接続</th><th>プロジェクトだけの連携</th><th></th></tr></thead>
        <tbody>
          <tr v-for="p in s.projects" :key="p.projectId">
            <td><input type="checkbox" :title='p.key + " を選ぶ"' :checked="picked(s, p.projectId)" @change="pick(s, p.projectId)"></td>
            <td class="key">{{ p.key }}</td>
            <td><RouterLink :to='"/p/" + p.key + "/settings/repos"'>{{ p.name }}</RouterLink></td>
            <td class="small usage-text">{{ usageText(p.usage) }}</td>
            <td class="small">{{ if (p.ownRepos > 0) p.ownRepos.toString + " 件" else "" }}</td>
            <td><button class="small" @click="s.editing := Some(p)">変更</button></td>
          </tr>
        </tbody>
      </table>
    </div>
    <Modal v-for="p in s.editing.mapC(_.toList)" :onClose="_ => s.editing := None">
      <h2>{{ p.name }}（{{ p.key }}）</h2>
      <p class="small">全プロジェクト共通の接続の使い方</p>
      <ScmUsageEditor :usage="p.usage" :onSave="u => save(s, List(p.projectId), u)" />
    </Modal>
  </div>
</template>

<style scoped>
h3 { margin: 1.4rem 0 .4rem; }
.usage-text { overflow-wrap: anywhere; }
</style>
