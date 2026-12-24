<script lang="scala">
import skea.web.*
import skea.web.parts.*
import io.circe.syntax.*
import skea.shared.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

// ソースコード管理との連携: 全プロジェクト共通の接続の使い方と、このプロジェクトだけの連携
case class State(scm: RV[Option[ProjectScmDto]] = RV(None))

def initState() = State()

def load(s: State): Unit = if (Store.isProjectAdmin.v) Api.get[ProjectScmDto](s"/api/projects/${Store.pid}/scm").foreach(d => s.scm := Some(d))
def mounted(s: State): Unit = load(s)

def save(s: State, u: ScmUsage): Unit =
  Toasts.report(Api.putUnit(s"/api/projects/${Store.pid}/scm", u.asJson)) { _ => Toasts.show("共通の接続の使い方を保存しました"); load(s); Store.changed() }

/** 共通の接続があるときだけ出す. */
def shown(s: State) = s.scm.mapC(_.filter(_.shared.nonEmpty).toList)
def key = Store.meta.mapC(_.map(_.project.key).getOrElse("KEY"))
def state(r: SharedRepoDto): String =
  if (r.failing) "取得に失敗しています（システム管理者に知らせてください）"
  else List(r.lastPolledAt.map(t => s"前回の取得 ${Fmt.ago(t)}"), r.lastHookAt.map(t => s"最後の Webhook ${Fmt.ago(t)}")).flatten.mkString("・")
</script>

<template>
  <section>
    <h2>リポジトリ連携</h2>
    <p class="muted small">コミットメッセージ・プルリクエストのタイトルや説明・ブランチ名に <code>{{ key }}-123</code> のようなタスクIDを書くと、そのタスクに自動でリンクされます。
      カスタムフィールドで「コミットのリンクにも使う」にすると、その値に書いたキー（移行元の Jira の課題キーなど）でもリンクされます。</p>
    <div v-for="d in shown(s)" class="panel">
      <h3>全プロジェクト共通の接続</h3>
      <p class="muted small">システム管理者がつないだリポジトリです。このプロジェクトで何も設定しなくても、タスクIDのあるコミットなどがリンクされます。</p>
      <div v-for="r in d.shared" class="row small shared"><b>{{ RepoList.label(r.provider) }}</b><a :href="Fmt.href(r.webUrl)" target="_blank" rel="noopener">{{ RepoList.rangeName(r.name, r.allRepos) }}</a>
        <span :class='if (r.failing) "error" else "muted"'>{{ state(r) }}</span></div>
      <p class="small">カスタムフィールドの値から探す移行元のキー：<b>{{ if (d.keys.isEmpty) "なし" else d.keys.mkString("、") }}</b>
        <span class="muted">（追加はシステム管理者に頼んでください）</span></p>
      <ScmUsageEditor :usage="d.usage" :onSave="u => save(s, u)" />
    </div>
    <h3>このプロジェクトだけの連携</h3>
    <p class="muted small">リポジトリ側に下の Webhook（push とプルリクエストのイベント）を設定してください。Webhook を設定できない場合は、アクセストークンを登録すると5分ごとにコミットとプルリクエストを取得します。
      同じリポジトリが共通の接続にもあるときは、こちらを優先します。</p>
    <RepoList :shared="false" :onChanged="_ => load(s)" />
  </section>
</template>

<style scoped>
h3 { margin: 1rem 0 .3rem; }
.panel h3 { margin-top: 0; }
.shared { gap: .5rem; flex-wrap: wrap; margin: .3rem 0; }
</style>
