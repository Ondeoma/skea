package skea.db

import sbirds.db.*

import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import skea.shared.*

import java.time.Instant
import java.util.UUID

/** タスクにリンクしたコミット・プルリクエスト・ブランチ。 */
trait TaskScmStore extends TxStore {
  this: TaskStore =>

  // ---------------------------------------------------------------- 接続の重なり

  /** 接続の相手（サービスとホスト）が同じか. */
  private def sameHost(a: Fragment, b: Fragment): Fragment = {
    def host(r: Fragment) = fr0"lower(split_part(split_part(" ++ r ++ fr0".web_url, '://', 2), '/', 1))"
    fr0"(" ++ a ++ fr0".provider = " ++ b ++ fr0".provider and " ++ host(a) ++ fr0" = " ++ host(b) ++ fr0")"
  }

  /**
   * 同じもの（コミット・プルリクエスト・ブランチ）が、別の接続で既に結び付いていれば、その接続とリポジトリ名. 二重に結び付けず、その行を使う
   * （共通の接続とプロジェクトの連携が、同じリポジトリを見ているとき. プロジェクトの連携が来たら、共通の接続の行を引き取る）.
   * 同時に来ても 1 つになるよう、タスクごとに順番に行う.
   */
  private def ownerC(table: Fragment,
                     item: Fragment,
                     taskId: UUID,
                     repoId: UUID,
                     repoName: String): ConnectionIO[(UUID, String)] =
    for {
      _ <- sql"select pg_advisory_xact_lock(hashtextextended(${"scm:" + taskId}, 0))::text".query[String].unique
      rows <-
      (fr"select x.repo_id, x.repo_name, r.project_id is null, n.project_id is null from" ++ table ++
        fr"""x join scm_repo r on r.id = x.repo_id join scm_repo n on n.id = $repoId and""" ++
        sameHost(fr0"r", fr0"n") ++
        fr"where x.task_id = $taskId and lower(coalesce(x.repo_name, r.name)) = lower($repoName) and" ++ item ++
        fr"order by (x.repo_id = $repoId) desc").query[(UUID, Option[String], Boolean, Boolean)].to[List]
      mine = (repoId, repoName)
      owner <- rows.headOption match {
        case None => mine.pure[ConnectionIO]
        case Some((id, name, _, _)) if id == repoId => (repoId, name.getOrElse(repoName)).pure[ConnectionIO]
        case Some((id, name, true, false)) =>
          (fr"update" ++ table ++ fr"x set repo_id = $repoId where x.task_id = $taskId and x.repo_id = $id and" ++
            fr"x.repo_name is not distinct from $name and" ++ item).update.run.as((repoId, name.getOrElse(repoName)))
        case Some((id, name, _, _)) => (id, name.getOrElse(repoName)).pure[ConnectionIO]
      }
    } yield owner

  /**
   * 接続 repoId に届いたことを反映してよい行か. 自分の行と、同じ相手を見る別の接続で結び付いた行（ownerC が 1 つにまとめたもの）.
   * プロジェクトの連携なら、そのプロジェクトのタスクだけ（ほかのプロジェクトのものは変えさせない）.
   */
  private def reachable(table: Fragment, repoId: UUID): Fragment =
    fr0"(" ++ table ++ fr".repo_id = $repoId or exists(select 1 from scm_repo r, scm_repo n, task nt where r.id =" ++
      table ++ fr0".repo_id and n.id = $repoId and nt.id = " ++ table ++ fr".task_id" ++
      fr"and (n.project_id is null or n.project_id = nt.project_id) and" ++ sameHost(fr0"r", fr0"n") ++ fr"))"

  /** 共通の接続で結び付いたもののうち、タスクのプロジェクトが「使わない」にしたものは見せない（x が結び付き、r が接続）. */
  private val visible: Fragment =
    fr"""(r.project_id is not null or not exists(
           select 1 from task vt join project_scm ps on ps.project_id = vt.project_id
           where vt.id = x.task_id and (ps.mode = 'off'
             or (ps.mode = 'selected' and lower(coalesce(x.repo_name, r.name)) <> all(ps.repos)))))"""

  // ---------------------------------------------------------------- コミット

  /** 見せてよいコミットが結び付いているか（検索の has:commits. t がタスク）. */
  private[db] val hasCommits: Fragment =
    fr"exists(select 1 from task_commit x join scm_repo r on r.id = x.repo_id where x.task_id = t.id and" ++ visible ++
      fr")"

  def commitsC(taskId: UUID): ConnectionIO[List[CommitDto]] =
    (fr"""select coalesce(x.repo_name, r.name), r.provider, x.sha, x.message, x.url, x.author, x.branch, x.committed_at
          from task_commit x join scm_repo r on r.id = x.repo_id where x.task_id = $taskId and""" ++ visible ++
      fr"order by x.committed_at desc").query[CommitDto].to[List]

  /** コミットをタスクにリンクする。新しくリンクしたら true。 */
  def linkCommit(taskId: UUID,
                 repoId: UUID,
                 repoName: String,
                 sha: String,
                 message: String,
                 url: String,
                 author: String,
                 branch: Option[String],
                 at: Instant): IO[Boolean] = tx(
    ownerC(fr"task_commit", fr"x.sha = $sha", taskId, repoId, repoName).flatMap((rid, name) =>
      sql"""insert into task_commit (task_id, repo_id, repo_name, sha, message, url, author, branch, committed_at)
            values ($taskId, $rid, $name, $sha, $message, $url, $author, $branch, $at) on conflict do nothing""".update.run
        .map(_ > 0)
    )
  )

  // ---------------------------------------------------------------- ブランチ

  def branchesC(taskId: UUID): ConnectionIO[List[BranchLinkDto]] =
    (fr"""select x.repo_name, r.provider, x.name, x.url, x.deleted_at is not null, x.updated_at
          from task_branch x join scm_repo r on r.id = x.repo_id where x.task_id = $taskId and""" ++ visible ++
      fr"order by (x.deleted_at is null) desc, x.updated_at desc").query[BranchLinkDto].to[List]

  /** ブランチをタスクにリンクする（あれば URL を新しくし、消した印を外す）。新しくリンクしたら true。 */
  def linkBranch(taskId: UUID, repoId: UUID, repoName: String, name: String, url: String): IO[Boolean] = tx(
    ownerC(fr"task_branch", fr"x.name = $name", taskId, repoId, repoName).flatMap((rid, rname) =>
      sql"""insert into task_branch (task_id, repo_id, repo_name, name, url) values ($taskId, $rid, $rname, $name, $url)
            on conflict (task_id, repo_id, repo_name, name) do update set
              url = case when excluded.url = '' then task_branch.url else excluded.url end, deleted_at = null, updated_at = now()
            returning (xmax = 0)""".query[Boolean].unique
    )
  )

  /** 消されたブランチに印を付ける（リンクは残す）。 */
  def markBranchDeleted(repoId: UUID, repoName: String, name: String): IO[Int] = tx(
    (fr"""update task_branch set deleted_at = now(), updated_at = now()
          where repo_name = $repoName and name = $name and deleted_at is null and""" ++
      reachable(fr0"task_branch", repoId)).update.run
  )

  // ---------------------------------------------------------------- プルリクエスト

  def pullsC(taskId: UUID): ConnectionIO[List[PullLinkDto]] =
    (fr"""select x.repo_name, r.provider, x.number, x.title, x.url, x.state, x.branch, x.ci_state, x.ci_url, x.updated_at
          from task_pull x join scm_repo r on r.id = x.repo_id where x.task_id = $taskId and""" ++ visible ++
      fr"order by (x.state = 'open') desc, x.updated_at desc").query[PullLinkDto].to[List]

  /**
   * プルリクエストをタスクにリンクする（あれば題名・状態・先頭を新しくする）。前の状態を返す（新しくリンクしたら None）。
   * 先頭が変わったら CI の結果を消す。何も変わっていなければ書かない（定期の取り込みで何度も読むので、更新の日時を動かさない）。
   */
  def linkPull(taskId: UUID,
               repoId: UUID,
               repoName: String,
               number: Int,
               title: String,
               url: String,
               state: String,
               branch: Option[String],
               headSha: Option[String]): IO[Option[String]] = tx(
    for {
      owner <- ownerC(fr"task_pull", fr"x.number = $number", taskId, repoId, repoName)
      (rid, name) = owner
      prev <- sql"""select state from task_pull where task_id = $taskId and repo_id = $rid and repo_name = $name
                    and number = $number for update""".query[String].option
      _ <- sql"""insert into task_pull (task_id, repo_id, repo_name, number, title, url, state, branch, head_sha)
                 values ($taskId, $rid, $name, $number, $title, $url, $state, $branch, $headSha)
                 on conflict (task_id, repo_id, repo_name, number) do update set title = excluded.title, url = excluded.url,
                   state = excluded.state, branch = excluded.branch,
                   ci_state = case when task_pull.head_sha is distinct from excluded.head_sha then null else task_pull.ci_state end,
                   ci_url = case when task_pull.head_sha is distinct from excluded.head_sha then null else task_pull.ci_url end,
                   ci_runs = case when task_pull.head_sha is distinct from excluded.head_sha then '{}'::jsonb
                             else task_pull.ci_runs end,
                   head_sha = excluded.head_sha, updated_at = now()
                 where (task_pull.title, task_pull.url, task_pull.state, task_pull.branch, task_pull.head_sha)
                   is distinct from (excluded.title, excluded.url, excluded.state, excluded.branch, excluded.head_sha)""".update.run
    } yield prev
  )

  /**
   * 先頭のコミットが sha のプルリクエストに、ワークフロー（workflow）の CI の結果を付ける。付けた数を返す。
   * 全体の結果は、失敗したものがあれば失敗（そのワークフローの URL）、無ければ成功、ほかは途中・その他とする。
   */
  def setPullCi(repoId: UUID, repoName: String, sha: String, workflow: String, state: String, url: String): IO[Int] = {
    val run = fr"jsonb_build_object($workflow::text, jsonb_build_object('state', $state::text, 'url', $url::text))"
    tx(
      (fr"update task_pull set ci_runs = task_pull.ci_runs ||" ++ run ++ fr""", updated_at = now(),
            (ci_state, ci_url) = (select e.value->>'state', e.value->>'url' from jsonb_each(task_pull.ci_runs ||""" ++
        run ++
        fr""") e order by case when e.value->>'state' in ('failure', 'timed_out', 'cancelled', 'action_required',
                 'startup_failure') then 0 when e.value->>'state' = 'success' then 2 else 1 end, e.key limit 1)
            where repo_name = $repoName and head_sha = $sha and""" ++ reachable(fr0"task_pull", repoId)).update.run
    )
  }

  /** キーの一覧から、そのプロジェクトのタスクを探す。 */
}
