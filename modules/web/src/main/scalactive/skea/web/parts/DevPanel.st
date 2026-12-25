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

/** 右ペインのアイコン（線画. 文字の記号は環境によって細く小さく出るため）. */
def icon(paths: String): String =
  s"""<svg viewBox="0 0 16 16" width="15" height="15" fill="none" stroke="currentColor" stroke-width="1.6" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">$paths</svg>"""
val branchIcon = icon("""<circle cx="4.5" cy="3.5" r="1.7"/><circle cx="4.5" cy="12.5" r="1.7"/><circle cx="11.5" cy="5" r="1.7"/><path d="M4.5 5.2v5.6M11.5 6.7c0 2.6-7 1.6-7 4.1"/>""")
val commitIcon = icon("""<circle cx="8" cy="8" r="2.8"/><path d="M1 8h4.2M10.8 8H15"/>""")
val pullIcon = icon("""<circle cx="4" cy="3.5" r="1.7"/><circle cx="4" cy="12.5" r="1.7"/><circle cx="12" cy="12.5" r="1.7"/><path d="M4 5.2v5.6M12 10.8V6a2 2 0 0 0-2-2H7.8M9.4 2.2 7.6 4l1.8 1.8"/>""")

/** 「すべて表示」で開くタブ. */
def firstTab(props: Props): String =
  if (props.pulls.nonEmpty) "pulls" else if (props.commits.nonEmpty) "commits" else "branches"

def firstLine(m: String): String = m.linesIterator.nextOption().getOrElse("")
</script>

<template>
  <div v-if="any(props)" class="dev">
    <div class="row dev-title">
      <h4 class="grp-title grow">開発</h4>
      <button class="ghost small dev-all" title="開発アクティビティを表示" @click="show(s, firstTab(props))">すべて表示 ›</button>
    </div>
    <button v-if="props.branches.nonEmpty" class="dev-row" @click='show(s, "branches")'>
      <span class="dev-icon" v-html="branchIcon"></span><span>ブランチ</span><b class="dev-num">{{ props.branches.size }}</b><span class="grow"></span>
      <span v-if="liveBranches(props) != props.branches.size" class="muted small">削除済み {{ props.branches.size - liveBranches(props) }}</span>
    </button>
    <button v-if="props.commits.nonEmpty" class="dev-row" @click='show(s, "commits")'>
      <span class="dev-icon" v-html="commitIcon"></span><span>コミット</span><b class="dev-num">{{ props.commits.size }}</b><span class="grow"></span>
      <span class="muted small">{{ latestCommit(props) }}</span>
    </button>
    <button v-if="props.pulls.nonEmpty" class="dev-row" @click='show(s, "pulls")'>
      <span class="dev-icon" v-html="pullIcon"></span><span>プルリクエスト</span><b class="dev-num">{{ props.pulls.size }}</b>
      <span class="dev-chips"><span v-for="p in pullSummary(props)" :key="p._1" :class='"pr-state pr-" + p._1'>{{ pullState(p._1) }} {{ p._2 }}</span></span>
    </button>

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
                  <td class="muted nowrap" :title="Fmt.dateTime(b.updatedAt)">{{ Fmt.ago(b.updatedAt) }}</td>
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
                  <td class="muted nowrap" :title="Fmt.dateTime(c.committedAt)">{{ Fmt.ago(c.committedAt) }}</td>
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
                  <td class="muted nowrap" :title="Fmt.dateTime(pr.updatedAt)">{{ Fmt.ago(pr.updatedAt) }}</td>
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
/* 背景より明るい面に載せ、アクセント色の縁とアイコンで見つけやすくする */
.dev { margin-top: .9rem; border: 1px solid color-mix(in srgb, var(--accent) 35%, var(--line)); border-radius: 9px; background: var(--card); overflow: hidden; }
.dev-title { flex-wrap: nowrap; padding: .35rem .4rem .35rem .7rem; background: var(--accent-weak); }
.dev-title .grp-title { margin: 0; }
.dev-all { color: var(--accent); white-space: nowrap; }
.dev-row { display: flex; flex-wrap: wrap; align-items: center; gap: .25rem .45rem; width: 100%; text-align: left; background: transparent; border: none;
  border-top: 1px solid var(--line); border-radius: 0; padding: .5rem .7rem; font-size: .88rem; color: var(--fg); cursor: pointer; }
.dev-row:hover { background: var(--hover); }
.dev-row:focus-visible { outline: 2px solid var(--accent); outline-offset: -2px; }
.dev-icon { display: inline-flex; color: var(--accent); flex: none; }
.dev-num { font-variant-numeric: tabular-nums; }
.dev-chips { display: flex; flex-wrap: wrap; gap: .25rem; margin-left: auto; }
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
