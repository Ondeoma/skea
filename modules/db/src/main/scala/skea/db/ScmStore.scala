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

/** 一括監視のリポジトリ 1 つを、どこまで読んだか. commitsDue はコミットを読んだ後に更新があったか. */
final case class ScmCursor(name: String, commitsAt: Option[Instant], pullsAt: Option[Instant], commitsDue: Boolean)

/** 共通のリポジトリ連携の、プロジェクトごとの使い方と、一括監視でどこまで読んだか. */
final class ScmStore(xa: Transactor[IO]) extends TxStore(xa) {

  // ---------------------------------------------------------------- プロジェクトごとの使い方

  def usage(projectId: UUID): IO[ScmUsage] =
    tx(sql"select mode, repos from project_scm where project_id = $projectId".query[(String, List[String])].option)
      .map(_.fold(ScmUsage.default)(ScmUsage(_, _)))

  /** 既定（使う）と違うプロジェクトの使い方. */
  def usages: IO[Map[UUID, ScmUsage]] =
    tx(sql"select project_id, mode, repos from project_scm".query[(UUID, String, List[String])].to[List])
      .map(_.map((p, m, rs) => p -> ScmUsage(m, rs)).toMap)

  def setUsage(projectId: UUID, u: ScmUsage): IO[Unit] = tx(
    sql"""insert into project_scm (project_id, mode, repos) values ($projectId, ${u.mode}, ${u.repos.toArray})
          on conflict (project_id) do update set mode = excluded.mode, repos = excluded.repos""".update.run.void
  )

  // ---------------------------------------------------------------- 移行元のキー

  def keys(projectId: UUID): IO[List[String]] =
    tx(sql"select prefix from project_scm_key where project_id = $projectId order by prefix".query[String].to[List])

  def allKeys: IO[Map[UUID, List[String]]] =
    tx(sql"select project_id, prefix from project_scm_key order by prefix".query[(UUID, String)].to[List])
      .map(_.groupMap(_._1)(_._2))

  def setKeys(projectId: UUID, keys: List[String]): IO[Unit] = tx(
    sql"delete from project_scm_key where project_id = $projectId and prefix <> all(${keys.toArray})".update.run *>
      sql"""insert into project_scm_key (project_id, prefix) select $projectId, unnest(${keys.toArray}::text[])
            on conflict do nothing""".update.run.void
  )

  /**
   * 取得が止まっている連携（アーカイブしたプロジェクトのものは除く）. 認証・権限の失敗はすぐに、ほかの失敗（つながらない・回数の上限など、
   * 待てば直ることがあるもの）は、最後に取得できてから 1 時間たったら入れる.
   */
  def alerts: IO[List[ScmAlertDto]] = tx(
    sql"""select r.id, r.provider, r.name, r.all_repos, p.key, r.last_error, r.last_error_auth, r.last_polled_at
          from scm_repo r left join project p on p.id = r.project_id
          where r.token_enc is not null and r.last_error is not null and not coalesce(p.archived, false)
            and (r.last_error_auth or r.last_polled_at is null or r.last_polled_at < now() - interval '1 hour')
          order by p.key nulls first, r.provider, r.name""".query[ScmAlertDto].to[List]
  )

  /** 共通の接続ごとの、結び付いているタスクの数とプロジェクトの数. */
  def linkCounts: IO[Map[UUID, (Int, Int)]] = tx(
    sql"""select x.repo_id, count(distinct t.id)::int, count(distinct t.project_id)::int from (
            select repo_id, task_id from task_commit union select repo_id, task_id from task_pull
            union select repo_id, task_id from task_branch) x
          join scm_repo r on r.id = x.repo_id and r.project_id is null
          join task t on t.id = x.task_id and t.deleted_at is null group by x.repo_id""".query[(
      UUID,
      Int,
      Int
    )].to[List]
  ).map(_.map((id, t, p) => id -> (t, p)).toMap)

  // ---------------------------------------------------------------- 一括監視でどこまで読んだか

  def hasCursors(repoId: UUID): IO[Boolean] =
    tx(sql"select exists(select 1 from scm_repo_cursor where repo_id = $repoId)".query[Boolean].unique)

  /**
   * 一覧で見つかったリポジトリと更新の日時を書く. 初めて見るもので、quietBefore より前から更新の無いものは、読んだことにする
   * （つないだ直後に、動いていないリポジトリまで全部読まないように. 古い分は「過去の分を取り込む」で読む）.
   */
  def seen(repoId: UUID, repos: List[(String, Instant)], quietBefore: Instant, now: Instant): IO[Unit] = tx(
    Update[(UUID, String, Instant, Option[Instant], Option[Instant])](
      """insert into scm_repo_cursor (repo_id, repo_name, updated_at, commits_at, pulls_at) values (?, ?, ?, ?, ?)
         on conflict (repo_id, repo_name) do update set
           updated_at = greatest(scm_repo_cursor.updated_at, excluded.updated_at)"""
    ).updateMany(repos.distinctBy(_._1).map { (n, at) =>
      val read = Option.when(at.isBefore(quietBefore))(now)
      (repoId, n, at, read, read)
    }).void
  )

  private val cursorCols: Fragment =
    fr"""select repo_name, commits_at, pulls_at, commits_at is null or updated_at > commits_at - interval '10 minutes'
         from scm_repo_cursor"""

  /** 読んだ後に更新されたリポジトリ（新しく更新された順）. 読んでいる間の更新を落とさないよう、10 分重ねる. */
  def pending(repoId: UUID, limit: Int): IO[List[ScmCursor]] = tx(
    (cursorCols ++ fr"""
          where repo_id = $repoId and (commits_at is null or pulls_at is null
            or updated_at > least(commits_at, pulls_at) - interval '10 minutes')
          order by updated_at desc limit $limit""").query[ScmCursor].to[List]
  )

  /** 最後にプルリクエストを読んだのが古い順（リポジトリの更新の日時が動かない変化も拾うため）. */
  def stalest(repoId: UUID, except: List[String], limit: Int): IO[List[ScmCursor]] = tx(
    (cursorCols ++ fr"""
          where repo_id = $repoId and repo_name <> all(${except.toArray}) order by pulls_at limit $limit""").query[
      ScmCursor
    ]
      .to[List]
  )

  def commitsRead(repoId: UUID, name: String, at: Instant): IO[Unit] = tx(
    sql"update scm_repo_cursor set commits_at = $at where repo_id = $repoId and repo_name = $name".update.run.void
  )

  def pullsRead(repoId: UUID, name: String, at: Instant): IO[Unit] = tx(
    sql"update scm_repo_cursor set pulls_at = $at where repo_id = $repoId and repo_name = $name".update.run.void
  )

  /** 監視する範囲を変えたとき、どこまで読んだかを忘れる（次の回に、一覧から読み直す）. */
  def forgetAll(repoId: UUID): IO[Unit] =
    tx(sql"delete from scm_repo_cursor where repo_id = $repoId".update.run.void)

  /** 無くなったリポジトリを忘れる. */
  def forget(repoId: UUID, name: String): IO[Unit] =
    tx(sql"delete from scm_repo_cursor where repo_id = $repoId and repo_name = $name".update.run.void)
}
