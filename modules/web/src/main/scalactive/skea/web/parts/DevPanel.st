<script lang="scala">
import skea.web.*
import skea.shared.*

// タスクにリンクした開発の情報（ブランチ・コミット・プルリクエスト）. 右ペインには数と状態だけを出し、押すとモーダルで一覧する
// （リポジトリごとにまとめ、タブで切り替える）. 何もリンクしていなければ何も出さない.
case class Props(branches: List[BranchLinkDto], commits: List[CommitDto], pulls: List[PullLinkDto])

case class State(open: RV[Option[String]] = RV(None))

def initState(props: Props) = State()

def show(s: State, tab: String): Unit = s.open := Some(tab)
def tabClass(s: State, name: String) = s.open.mapC(x => if (x.contains(name)) "active" else "")
def isTab(s: State, name: String) = s.open.mapC(_.contains(name))

def any(props: Props): Boolean = props.branches.nonEmpty || props.commits.nonEmpty || props.pulls.nonEmpty

/** リポジトリ（サービスの名前と、リポジトリの名前）ごとに、出てきた順にまとめる. */
def byRepo[A](xs: List[A])(repo: A => String, provider: A => String): List[(String, String, List[A])] =
  xs.map(x => (repo(x), provider(x))).distinct.map((r, p) => (r, p, xs.filter(x => repo(x) == r && provider(x) == p)))

def providerName(p: String): String = p match {
  case "github" => "GitHub"
  case "gitlab" => "GitLab"
  case "bitbucket" => "Bitbucket Cloud"
  case "spiwakawaka" => "spiwakawaka"
  case other => other
}

/** プルリクエストの状態と CI の表示. */
def pullState(st: String): String = st match {
  case "open" => "オープン"
  case "merged" => "マージ済み"
  case _ => "クローズ"
}
def ciLabel(st: String): String = st match {
  case "success" => "✓ 成功"
  case "failure" | "error" => "✗ 失敗"
  case "cancelled" => "取り消し"
  case other => other
}

/** 右ペインのプルリクエストの要約（状態ごとの数. 例: マージ済み 2・オープン 1）. */
def pullSummary(props: Props): List[(String, Int)] =
  List("open", "merged", "closed").map(st => st -> props.pulls.count(p => if (st == "closed") p.state != "open" && p.state != "merged" else p.state == st))
    .filter(_._2 > 0)

def latestCommit(props: Props): String = props.commits.map(_.committedAt).maxOption.fold("")(t => Fmt.ago(t))
def liveBranches(props: Props): Int = props.branches.count(!_.deleted)
def firstLine(m: String): String = m.linesIterator.nextOption().getOrElse("")
</script>

<template>
  <div v-if="any(props)" class="field dev">
    <span>開発</span>
    <button v-if="props.branches.nonEmpty" class="dev-row" @click='show(s, "branches")'>
      <span class="dev-icon">⑂</span><span class="grow">ブランチ {{ props.branches.size }}</span>
      <span v-if="liveBranches(props) != props.branches.size" class="muted small">削除済み {{ props.branches.size - liveBranches(props) }}</span>
    </button>
    <button v-if="props.commits.nonEmpty" class="dev-row" @click='show(s, "commits")'>
      <span class="dev-icon">◉</span><span class="grow">コミット {{ props.commits.size }}</span>
      <span class="muted small">{{ latestCommit(props) }}</span>
    </button>
    <button v-if="props.pulls.nonEmpty" class="dev-row" @click='show(s, "pulls")'>
      <span class="dev-icon">⇄</span><span class="grow">プルリクエスト {{ props.pulls.size }}</span>
      <span class="dev-chips"><span v-for="p in pullSummary(props)" :key="p._1" :class='"pr-state pr-" + p._1'>{{ pullState(p._1) }} {{ p._2 }}</span></span>
    </button>
    <button class="ghost small dev-all" @click='show(s, if (props.pulls.nonEmpty) "pulls" else if (props.commits.nonEmpty) "commits" else "branches")'>☰ 開発アクティビティを表示</button>

    <Modal v-if="s.open.mapC(_.isDefined)" :xwide="true" :onClose="_ => s.open := None">
      <div class="dev-modal">
        <div class="row dev-head"><h2 class="grow">開発</h2><button class="ghost" @click="s.open := None" title="閉じる">✕</button></div>
        <nav class="tabs">
          <button :class='tabClass(s, "branches")' @click='show(s, "branches")'>ブランチ（{{ props.branches.size }}）</button>
          <button :class='tabClass(s, "commits")' @click='show(s, "commits")'>コミット（{{ props.commits.size }}）</button>
          <button :class='tabClass(s, "pulls")' @click='show(s, "pulls")'>プルリクエスト（{{ props.pulls.size }}）</button>
        </nav>

        <template v-if='isTab(s, "branches")'>
          <p v-if="props.branches.isEmpty" class="muted">リンクしたブランチはありません。ブランチ名にタスクIDを入れるとリンクされます。</p>
          <section v-for="g in byRepo(props.branches)(_.repoName, _.provider)" :key='g._2 + ":" + g._1' class="repo">
            <h3>{{ g._1 }} <span class="muted small">（{{ providerName(g._2) }}）</span></h3>
            <table class="dev-table">
              <thead><tr><th>ブランチ</th><th>状態</th><th>更新日</th></tr></thead>
              <tbody>
                <tr v-for="b in g._3" :key="b.name">
                  <td>
                    <a v-if="b.url.nonEmpty" :href="Fmt.href(b.url)" target="_blank" rel="noopener" :class='if (b.deleted) "key branch-deleted" else "key"'>{{ b.name }}</a>
                    <span v-else :class='if (b.deleted) "key branch-deleted" else "key"'>{{ b.name }}</span>
                  </td>
                  <td><span v-if="b.deleted" class="muted">削除済み</span><span v-else>あり</span></td>
                  <td class="muted nowrap">{{ Fmt.ago(b.updatedAt) }}</td>
                </tr>
              </tbody>
            </table>
          </section>
        </template>

        <template v-if='isTab(s, "commits")'>
          <p v-if="props.commits.isEmpty" class="muted">リンクしたコミットはありません。コミットメッセージにタスクIDを入れるとリンクされます。</p>
          <section v-for="g in byRepo(props.commits)(_.repoName, _.provider)" :key='g._2 + ":" + g._1' class="repo">
            <h3>{{ g._1 }} <span class="muted small">（{{ providerName(g._2) }}）</span></h3>
            <table class="dev-table">
              <thead><tr><th>コミット</th><th>メッセージ</th><th>作成者</th><th>ブランチ</th><th>日時</th></tr></thead>
              <tbody>
                <tr v-for="c in g._3" :key="c.sha">
                  <td><a :href="Fmt.href(c.url)" target="_blank" rel="noopener" class="key">{{ c.sha.take(8) }}</a></td>
                  <td class="grow-cell" :title="c.message">{{ firstLine(c.message) }}</td>
                  <td class="nowrap">{{ c.author }}</td>
                  <td class="muted nowrap">{{ c.branch.getOrElse("") }}</td>
                  <td class="muted nowrap">{{ Fmt.ago(c.committedAt) }}</td>
                </tr>
              </tbody>
            </table>
          </section>
        </template>

        <template v-if='isTab(s, "pulls")'>
          <p v-if="props.pulls.isEmpty" class="muted">リンクしたプルリクエストはありません。タイトル・説明・ブランチ名にタスクIDを入れるとリンクされます。</p>
          <section v-for="g in byRepo(props.pulls)(_.repoName, _.provider)" :key='g._2 + ":" + g._1' class="repo">
            <h3>{{ g._1 }} <span class="muted small">（{{ providerName(g._2) }}）</span></h3>
            <table class="dev-table">
              <thead><tr><th>ID</th><th>要約</th><th>ステータス</th><th>CI</th><th>更新日</th></tr></thead>
              <tbody>
                <tr v-for="pr in g._3" :key="pr.number">
                  <td><a :href="Fmt.href(pr.url)" target="_blank" rel="noopener" class="key">#{{ pr.number }}</a></td>
                  <td class="grow-cell">
                    <a :href="Fmt.href(pr.url)" target="_blank" rel="noopener">{{ pr.title }}</a>
                    <div v-if="pr.branch.isDefined" class="muted small key">{{ pr.branch.getOrElse("") }}</div>
                  </td>
                  <td><span :class='"pr-state pr-" + pr.state'>{{ pullState(pr.state) }}</span></td>
                  <td>
                    <a v-if="pr.ciState.isDefined" :href='Fmt.href(pr.ciUrl.getOrElse(""))' target="_blank" rel="noopener"
                      :class='"pr-ci pr-ci-" + pr.ciState.getOrElse("")'>{{ ciLabel(pr.ciState.getOrElse("")) }}</a>
                  </td>
                  <td class="muted nowrap">{{ Fmt.ago(pr.updatedAt) }}</td>
                </tr>
              </tbody>
            </table>
          </section>
        </template>
      </div>
    </Modal>
  </div>
</template>

<style scoped>
.dev { display: flex; flex-direction: column; gap: .25rem; }
.dev-row { display: flex; align-items: center; gap: .5rem; width: 100%; text-align: left; background: transparent; border: 1px solid transparent; border-radius: 6px; padding: .3rem .4rem; font-size: .85rem; color: inherit; cursor: pointer; }
.dev-row:hover { background: var(--hover, rgba(127, 127, 127, .12)); border-color: var(--line); }
.dev-row { flex-wrap: wrap; }
.dev-chips { flex-basis: 100%; display: flex; flex-wrap: wrap; gap: .25rem; padding-left: 1.6rem; }
.dev-icon { width: 1.1rem; text-align: center; opacity: .7; flex: none; }
.dev-all { align-self: flex-start; }
.dev-modal { display: flex; flex-direction: column; gap: .75rem; max-height: 80vh; overflow: auto; }
.dev-head h2 { margin: 0; }
.repo h3 { margin: .5rem 0 .25rem; font-size: 1rem; }
.dev-table { width: 100%; border-collapse: collapse; font-size: .85rem; }
.dev-table th { white-space: nowrap; text-align: left; font-weight: 600; color: var(--muted); border-bottom: 1px solid var(--line); padding: .35rem .5rem; }
.dev-table td { border-bottom: 1px solid var(--line); padding: .4rem .5rem; vertical-align: top; }
.grow-cell { width: 100%; word-break: break-word; }
.nowrap { white-space: nowrap; }
.pr-state { border-radius: 999px; padding: 0 .5rem; font-size: .75rem; color: #fff; flex: none; white-space: nowrap; }
.pr-open { background: #16a34a; }
.pr-merged { background: #7c3aed; }
.pr-closed { background: #6b7280; }
.pr-ci { font-size: .75rem; white-space: nowrap; }
.pr-ci-success { color: #16a34a; }
.pr-ci-failure, .pr-ci-error { color: #dc2626; }
.branch-deleted { text-decoration: line-through; }
</style>
