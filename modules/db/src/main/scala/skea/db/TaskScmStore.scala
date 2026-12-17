package skea.db

import sbirds.db.*

import cats.effect.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import skea.shared.*

import java.time.Instant
import java.util.UUID

/** タスクにリンクしたコミット・プルリクエスト・ブランチ。 */
trait TaskScmStore extends TxStore {
  this: TaskStore =>

  // ---------------------------------------------------------------- コミット

  def commitsC(taskId: UUID): ConnectionIO[List[CommitDto]] =
    sql"""select coalesce(c.repo_name, r.name), r.provider, c.sha, c.message, c.url, c.author, c.branch, c.committed_at
          from task_commit c join scm_repo r on r.id = c.repo_id where c.task_id = $taskId order by c.committed_at desc""".query[
      CommitDto
    ].to[List]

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
    sql"""insert into task_commit (task_id, repo_id, repo_name, sha, message, url, author, branch, committed_at)
          values ($taskId, $repoId, $repoName, $sha, $message, $url, $author, $branch, $at) on conflict do nothing""".update.run.map(
      _ > 0
    )
  )

  // ---------------------------------------------------------------- ブランチ

  def branchesC(taskId: UUID): ConnectionIO[List[BranchLinkDto]] =
    sql"""select b.repo_name, r.provider, b.name, b.url, b.deleted_at is not null, b.updated_at
          from task_branch b join scm_repo r on r.id = b.repo_id where b.task_id = $taskId
          order by (b.deleted_at is null) desc, b.updated_at desc""".query[BranchLinkDto].to[List]

  /** ブランチをタスクにリンクする（あれば URL を新しくし、消した印を外す）。新しくリンクしたら true。 */
  def linkBranch(taskId: UUID, repoId: UUID, repoName: String, name: String, url: String): IO[Boolean] = tx(
    sql"""insert into task_branch (task_id, repo_id, repo_name, name, url) values ($taskId, $repoId, $repoName, $name, $url)
          on conflict (task_id, repo_id, repo_name, name) do update set
            url = case when excluded.url = '' then task_branch.url else excluded.url end, deleted_at = null, updated_at = now()
          returning (xmax = 0)""".query[Boolean].unique
  )

  /** 消されたブランチに印を付ける（リンクは残す）。 */
  def markBranchDeleted(repoId: UUID, repoName: String, name: String): IO[Int] = tx(
    sql"""update task_branch set deleted_at = now(), updated_at = now()
          where repo_id = $repoId and repo_name = $repoName and name = $name and deleted_at is null""".update.run
  )

  // ---------------------------------------------------------------- プルリクエスト

  def pullsC(taskId: UUID): ConnectionIO[List[PullLinkDto]] =
    sql"""select p.repo_name, r.provider, p.number, p.title, p.url, p.state, p.branch, p.ci_state, p.ci_url, p.updated_at
          from task_pull p join scm_repo r on r.id = p.repo_id where p.task_id = $taskId
          order by (p.state = 'open') desc, p.updated_at desc""".query[PullLinkDto].to[List]

  /**
   * プルリクエストをタスクにリンクする（あれば題名・状態・先頭を新しくする）。前の状態を返す（新しくリンクしたら None）。
   * 先頭が変わったら CI の結果を消す。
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
      prev <- sql"""select state from task_pull where task_id = $taskId and repo_id = $repoId and repo_name = $repoName
                    and number = $number for update""".query[String].option
      _ <- sql"""insert into task_pull (task_id, repo_id, repo_name, number, title, url, state, branch, head_sha)
                 values ($taskId, $repoId, $repoName, $number, $title, $url, $state, $branch, $headSha)
                 on conflict (task_id, repo_id, repo_name, number) do update set title = excluded.title, url = excluded.url,
                   state = excluded.state, branch = excluded.branch,
                   ci_state = case when task_pull.head_sha is distinct from excluded.head_sha then null else task_pull.ci_state end,
                   ci_url = case when task_pull.head_sha is distinct from excluded.head_sha then null else task_pull.ci_url end,
                   ci_runs = case when task_pull.head_sha is distinct from excluded.head_sha then '{}'::jsonb
                             else task_pull.ci_runs end,
                   head_sha = excluded.head_sha, updated_at = now()""".update.run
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
            where repo_id = $repoId and repo_name = $repoName and head_sha = $sha""").update.run
    )
  }

  /** キーの一覧から、そのプロジェクトのタスクを探す。 */
}
