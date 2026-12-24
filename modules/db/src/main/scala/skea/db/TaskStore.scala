package skea.db

import sbirds.db.*

import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import doobie.postgres.circe.jsonb.implicits.*
import io.circe.Json
import skea.shared.*

import java.util.UUID

/**
 * タスクと、それに付くもの（ラベル・ウォッチャー・リンク・依存関係・作業時間・コメント・添付・コミット・変更履歴）。
 * 書き込み・つながり・取り込み・コメント・作業時間・コミット・変更履歴はそれぞれの trait（Task*Store）に分けてあり、ここには読み取りを置く。
 */
final class TaskStore(xa: Transactor[IO])
  extends TxStore(xa)
  with TaskWriteStore
  with TaskTransferStore
  with TaskRelationStore
  with TaskImportStore
  with TaskCommentStore
  with TaskWorklogStore
  with TaskScmStore
  with TaskEventStore {

  // ---------------------------------------------------------------- 読み取り

  private[db] val coreCols =
    fr"""t.id, t.project_id, t.number, t.key, t.parent_id, t.title, t.description, t.status_id, t.sprint_id, t.assignee_id, t.reporter_id,
         t.start_date, t.due_date, t.rank, t.version, t.resolved_at, t.created_at, t.updated_at, t.priority, t.type"""

  def coreC(id: UUID): ConnectionIO[Option[TaskCore]] =
    (fr"select" ++ coreCols ++ fr"from task t where t.id = $id and t.deleted_at is null").query[TaskCore].option

  def core(id: UUID): IO[Option[TaskCore]] = tx(coreC(id))

  /** キーのタスク。別のプロジェクトへ移したタスクは、前のキーでも引ける（今そのキーのタスクがあれば、そちら）。 */
  def coreByKey(key: String): IO[Option[TaskCore]] = {
    val k = key.trim.toUpperCase
    tx((fr"select" ++ coreCols ++
      fr"""from task t where t.deleted_at is null
             and (t.key = $k or t.id = (select a.task_id from task_key_alias a where a.key = $k))
           order by (t.key = $k) desc limit 1""").query[TaskCore].option)
  }

  /** TaskDto の列。 */
  private[db] val dtoSelect: Fragment =
    fr"""select t.id, t.key, t.project_id, t.parent_id, t.title, t.status_id, t.sprint_id,
           a.id,""" ++ UserSql.shownName("a") ++ fr""", a.avatar_url, r.id,""" ++ UserSql.shownName("r") ++
      fr""", r.avatar_url,
           t.start_date::text, t.due_date::text,
           coalesce((select sum(w.minutes) from worklog w where w.task_id = t.id), 0)::int,
           t.rank,
           coalesce((select array_agg(tl.label_id) from task_label tl where tl.task_id = t.id), '{}'),
           sub.n, sub.done,
           (select count(*) from comment cm where cm.task_id = t.id and cm.deleted_at is null)::int,
           t.version, t.created_at, t.updated_at, t.resolved_at, t.priority, t.type, t.inquiry
         from task t left join app_user a on a.id = t.assignee_id left join app_user r on r.id = t.reporter_id
         left join lateral (
           select count(*)::int as n, (count(*) filter (where cs.category = 'done'))::int as done
           from task c join status cs on cs.id = c.status_id where c.parent_id = t.id and c.deleted_at is null) sub on true"""

  def dtoC(id: UUID): ConnectionIO[Option[TaskDto]] =
    (dtoSelect ++ fr"where t.id = $id and t.deleted_at is null").query[TaskDto].option

  def dto(id: UUID): IO[Option[TaskDto]] = tx(dtoC(id))

  /** タスクの ID → プロジェクトの ID（消したタスクは含めない）。 */
  def projectsOf(ids: List[UUID]): IO[Map[UUID, UUID]] =
    if ids.isEmpty then IO.pure(Map.empty)
    else
      tx(sql"select id, project_id from task where id = any(${ids.toArray}) and deleted_at is null".query[(UUID, UUID)]
        .to[List]).map(_.toMap)

  def dtos(ids: List[UUID]): IO[List[TaskDto]] =
    if ids.isEmpty then IO.pure(Nil)
    else
      tx((dtoSelect ++ fr"where t.id = any(${ids.toArray}) and t.deleted_at is null").query[TaskDto].to[List])
        .map { ts =>
          val m = ts.map(t => t.id -> t).toMap; ids.flatMap(m.get)
        }

  private val byRank = fr"""order by t.rank collate "C", t.number"""

  /** アクティブなスプリントのタスク（カンバン）。hideDoneAfterDays があれば、完了してその日数を過ぎたタスクを出さない（ヘルプデスク）。 */
  def board(projectId: UUID, sprintId: UUID, hideDoneAfterDays: Option[Int] = None): IO[List[TaskDto]] = tx(
    (dtoSelect ++ fr"where t.project_id = $projectId and t.sprint_id = $sprintId and t.deleted_at is null" ++
      hideDoneAfterDays.fold(Fragment.empty)(d =>
        fr"""and not (exists(select 1 from status s where s.id = t.status_id and s.category = 'done')
                      and coalesce(t.resolved_at, t.updated_at) < now() - make_interval(days => $d))"""
      ) ++ byRank).query[TaskDto].to[List]
  )

  /** バックログ: 完了していないスプリントのタスクと、スプリントのない未完了のタスク。 */
  def backlog(projectId: UUID): IO[List[TaskDto]] = tx(
    (dtoSelect ++ fr"""join status s on s.id = t.status_id left join sprint sp on sp.id = t.sprint_id
         where t.project_id = $projectId and t.deleted_at is null
           and ((t.sprint_id is not null and sp.state <> 'closed') or (t.sprint_id is null and s.category <> 'done'))""" ++
      byRank)
      .query[TaskDto].to[List]
  )

  /** プロジェクトのすべてのタスク（ガントチャート）と依存関係。 */
  def gantt(projectId: UUID, includeDone: Boolean): IO[GanttDto] = tx(
    for {
      ts <-
      (dtoSelect ++ fr"join status s on s.id = t.status_id where t.project_id = $projectId and t.deleted_at is null" ++
        (if includeDone then Fragment.empty else fr"and s.category <> 'done'") ++ byRank).query[TaskDto].to[List]
      ids = ts.map(_.id).toArray
      ds <- sql"""select predecessor_id, successor_id, kind from task_dependency
                  where predecessor_id = any($ids) and successor_id = any($ids)""".query[DependencyDto].to[List]
      ms <-
        sql"select id, name, date::text, color from milestone where project_id = $projectId order by date, name".query[
          MilestoneDto
        ].to[List]
    } yield GanttDto(ts, ds, ms)
  )

  def subtasksC(id: UUID): ConnectionIO[
    List[TaskDto]
  ] = (dtoSelect ++ fr"where t.parent_id = $id and t.deleted_at is null" ++ byRank).query[TaskDto].to[List]

  private def refC(where: Fragment): ConnectionIO[List[TaskRef]] =
    (fr"select t.id, t.key, t.title, s.name, s.category from task t join status s on s.id = t.status_id" ++
      where).query[TaskRef].to[List]

  /** タスクごとの属するエピック（自分がエピックなら自分、でなければ一番近い祖先のエピック）. エピックの無いタスクは入らない. */
  def epicsOf(ids: List[UUID]): IO[Map[UUID, TaskRef]] =
    if (ids.isEmpty) IO.pure(Map.empty)
    else tx(
      sql"""with recursive up(start, id, parent_id, depth) as (
              select id, id, parent_id, 0 from task where id = any(${ids.toArray})
              union all select up.start, t.id, t.parent_id, up.depth + 1 from task t join up on t.id = up.parent_id where up.depth < 50)
            select distinct on (up.start) up.start, t.id, t.key, t.title, s.name, s.category
            from up join task t on t.id = up.id join status s on s.id = t.status_id
            where t.type = 'epic' and t.deleted_at is null order by up.start, up.depth"""
        .query[(UUID, TaskRef)].to[List].map(_.toMap)
    )

  /** 親から順の祖先（ルートが先頭）。 */
  def ancestorsC(id: UUID): ConnectionIO[List[TaskRef]] =
    sql"""with recursive up(id, parent_id, depth) as (
            select id, parent_id, 0 from task where id = $id
            union all select t.id, t.parent_id, up.depth + 1 from task t join up on t.id = up.parent_id where up.depth < 50)
          select t.id, t.key, t.title, s.name, s.category from up join task t on t.id = up.id join status s on s.id = t.status_id
          where up.depth > 0 order by up.depth desc""".query[TaskRef].to[List]

  /** 子孫（自分を含まない）。 */
  def descendantIdsC(id: UUID): ConnectionIO[List[UUID]] =
    sql"""with recursive down(id, depth) as (
            select id, 0 from task where parent_id = $id
            union all select t.id, d.depth + 1 from task t join down d on t.parent_id = d.id where d.depth < 50)
          select id from down""".query[UUID].to[List]

  /** タスクの詳細の画面に出すもの一式（1つのトランザクションで読む）。 */
  def detail(id: UUID): IO[Option[TaskDetailParts]] =
    tx(dtoC(id).flatMap(_.flatTraverse { t =>
      coreC(id).flatMap(_.traverse { c =>
        for {
          anc <- ancestorsC(id)
          subs <- subtasksC(id)
          ws <-
            sql"select u.id, u.name, u.avatar_url from task_watcher w join app_user u on u.id = w.user_id where w.task_id = $id order by u.name"
              .query[UserBrief].to[List]
          lks <- linksC(id)
          pre <- refC(
            fr"join task_dependency d on d.predecessor_id = t.id where d.successor_id = $id and t.deleted_at is null"
          )
          suc <- refC(
            fr"join task_dependency d on d.successor_id = t.id where d.predecessor_id = $id and t.deleted_at is null"
          )
          fs <-
            sql"select field_id::text, value from task_field_value where task_id = $id".query[(String, Json)].to[List]
          cms <- commitsC(id)
          prs <- pullsC(id)
          brs <- branchesC(id)
          ats <- attachmentsC(id)
          ev <- sql"select coalesce(max(id), 0) from task_event where project_id = ${t.projectId}".query[Long].unique
        } yield TaskDetailParts(t, c, anc, subs, ws, lks, pre, suc, fs.toMap, cms, ats, ev, prs, brs)
      })
    }))

  def links(id: UUID): IO[List[TaskLinkDto]] = tx(linksC(id))

  /** サブタスク・リンク先のタスク（自動化の for_each）。 */
  def subtaskIds(id: UUID): IO[List[UUID]] =
    tx(sql"select id from task where parent_id = $id and deleted_at is null order by rank collate \"C\"".query[
      UUID
    ].to[List])

  def linkedIds(id: UUID): IO[List[UUID]] = tx(linksC(id)).map(_.flatMap(_.target.map(_.id)))

  // ---------------------------------------------------------------- 外部のサービスからの参照（skiwi）

  /** タスクIDから (プロジェクト, タスク)。移したタスクは前のキーでも引ける。 */
  def lookup(keys: List[String]): IO[List[(UUID, TaskLookupDto)]] =
    if keys.isEmpty then IO.pure(Nil)
    else
      tx(sql"""select distinct on (k) t.project_id, k, t.key, t.title, t.type, s.name, s.category, s.color
                  from unnest(${keys.map(_.trim.toUpperCase).distinct.toArray}) as k
                  left join task_key_alias a on a.key = k
                  join task t on (t.key = k or t.id = a.task_id) and t.deleted_at is null
                  join status s on s.id = t.status_id
                  order by k, (t.key = k) desc"""
        .query[(UUID, TaskLookupDto)].to[List])

  /**
   * キーのタスク（projectId があれば、そのプロジェクトのキーだけ. 無ければ全プロジェクト）。別のプロジェクトへ移したタスクも前のキーで引ける
   * （今そのキーのタスクがあれば、そちら）。
   */
  def idsByKeys(projectId: Option[UUID], keys: List[String]): IO[Map[String, UUID]] =
    if keys.isEmpty then IO.pure(Map.empty)
    else {
      def in(col: Fragment) = projectId.fold(Fragment.empty)(p => fr"and" ++ col ++ fr"= $p")
      tx(
        (fr"""select a.key, t.id from task_key_alias a join task t on t.id = a.task_id
              where a.key = any(${keys.toArray}) and t.deleted_at is null
              and not exists(select 1 from task l where l.key = a.key and l.deleted_at is null)""" ++ in(
          fr0"a.project_id "
        ) ++ fr"""union all select t.key, t.id from task t
              where t.key = any(${keys.toArray}) and t.deleted_at is null""" ++ in(fr0"t.project_id "))
          .query[(String, UUID)].to[List]
      ).map(_.toMap)
    }

  /**
   * 「コミットのリンクにも使う」カスタムフィールド（テキスト）の値に、キーのどれかを含む、そのプロジェクトのタスク（キー → タスク）。
   * 値の中のキーは、前後が英数字・-・_ でない所だけを数える（NEW-1 で NEW-12 を拾わない）。
   */
  def idsByFieldKeys(projectId: UUID, keys: List[String]): IO[List[(String, UUID)]] =
    fieldKeys(keys, fr"and t.project_id = $projectId")

  /** 同じ探し方で、移行元のキー（NEW-123 の NEW）をシステム管理者が登録したプロジェクトのタスクだけ（全プロジェクト共通の接続）. */
  def idsByRegisteredKeys(keys: List[String]): IO[List[(String, UUID)]] = {
    val prefixes = keys.map(_.takeWhile(_ != '-')).distinct
    fieldKeys(
      keys,
      fr"""and t.project_id in (select project_id from project_scm_key where prefix = any(${prefixes.toArray}))
           and exists(select 1 from project_scm_key pk
                      where pk.project_id = t.project_id and pk.prefix = split_part(k.m[2], '-', 1))"""
    )
  }

  private def fieldKeys(keys: List[String], scope: Fragment): IO[List[(String, UUID)]] =
    if keys.isEmpty then IO.pure(Nil)
    else
      tx(
        (fr"""select distinct k.m[2], t.id from task t
                join task_field_value v on v.task_id = t.id
                join custom_field f on f.id = v.field_id and f.scm_key and f.kind in ('text', 'textarea')
                  and f.project_id = t.project_id
                cross join lateral regexp_matches(upper(v.value #>> '{}'),
                  '(^|[^A-Z0-9_-])([A-Z][A-Z0-9]{1,9}-[1-9][0-9]*)(?![A-Z0-9_])', 'g') as k(m)
              where k.m[2] = any(${keys.toArray}) and t.deleted_at is null""" ++ scope).query[(String, UUID)].to[List]
      )
}
