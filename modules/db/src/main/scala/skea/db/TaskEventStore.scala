package skea.db

import sbirds.db.*

import cats.effect.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import doobie.postgres.circe.jsonb.implicits.*
import io.circe.Json
import skea.shared.*

import java.time.LocalDate
import java.util.UUID

/** タスクの変更履歴（画面の自動同期・即時の反映）と期限の通知。 */
trait TaskEventStore extends TxStore {
  this: TaskStore =>

  def eventC(projectId: UUID,
             taskId: Option[UUID],
             actor: Option[UUID],
             via: String,
             kind: String,
             detail: Json): ConnectionIO[Long] =
    sql"""insert into task_event (project_id, task_id, actor_id, via, kind, detail) values ($projectId, $taskId, $actor, $via, $kind, $detail)
          returning id""".query[Long].unique

  def event(projectId: UUID,
            taskId: Option[UUID],
            actor: Option[UUID],
            via: String,
            kind: String,
            detail: Json): IO[Long] =
    tx(eventC(projectId, taskId, actor, via, kind, detail))

  private val eventSelect =
    fr"""select e.id, e.project_id, e.task_id, t.key, u.id,""" ++ UserSql.shownName("u") ++
      fr""", u.avatar_url, e.via, e.kind, e.detail, e.at
         from task_event e left join task t on t.id = e.task_id left join app_user u on u.id = e.actor_id"""

  /** since より新しい変更（画面の自動同期）。 */
  def changes(projectId: UUID, since: Long, limit: Int): IO[ChangesDto] = tx(
    for {
      evs <- (eventSelect ++ fr"where e.project_id = $projectId and e.id > $since order by e.id limit $limit").query[
        EventDto
      ].to[List]
      latest <- sql"select coalesce(max(id), 0) from task_event where project_id = $projectId".query[Long].unique
    } yield ChangesDto(evs, latest)
  )

  /** タスクの変更履歴（新しい順）。 */
  def history(taskId: UUID, limit: Int): IO[List[EventDto]] =
    tx((eventSelect ++ fr"where e.task_id = $taskId order by e.id desc limit $limit").query[EventDto].to[List])

  /** プロジェクトの最近の活動。 */
  def activity(projectId: UUID, before: Option[Long], limit: Int): IO[List[EventDto]] =
    tx((eventSelect ++ fr"where e.project_id = $projectId" ++ before.fold(Fragment.empty)(b => fr"and e.id < $b") ++
      fr"order by e.id desc limit $limit").query[EventDto].to[List])

  // ---------------------------------------------------------------- 期限の通知

  // ---------------------------------------------------------------- 即時の反映（SSE）

  /** after より新しい変更履歴の (id, プロジェクト)。 */
  /** after より後と、gaps（読み位置のすき間. まだ見えていなかった番号）の変更履歴の (番号, プロジェクト)。 */
  def eventsAfter(after: Long, gaps: List[Long] = Nil): IO[List[(Long, UUID)]] =
    tx(sql"select id, project_id from task_event where id > $after or id = any(${gaps.toArray}) order by id limit 1000"
      .query[(Long, UUID)].to[List])

  def latestEvent: IO[Long] = tx(sql"select coalesce(max(id), 0) from task_event".query[Long].unique)

  /** 直近の window の間の通知の (通知, 受けたユーザー)。 */
  def notifiedWithin(window: scala.concurrent.duration.FiniteDuration): IO[List[(UUID, UUID)]] = {
    val ms = window.toMillis
    tx(sql"select id, user_id from notification where at > now() - make_interval(secs => $ms / 1000.0)".query[(
      UUID,
      UUID
    )].to[List])
  }

  /** 期日が今日・明日で未完了、または期限切れになったタスク（担当者あり）。 */
  def dueSoon(today: LocalDate): IO[List[(UUID, UUID, String, String, LocalDate, UUID)]] = tx(
    sql"""select t.id, t.project_id, t.key, t.title, t.due_date, t.assignee_id from task t join status s on s.id = t.status_id
          where t.deleted_at is null and s.category <> 'done' and t.assignee_id is not null
            and t.due_date between ${today.minusDays(1)} and ${today.plusDays(1)}"""
      .query[(UUID, UUID, String, String, LocalDate, UUID)].to[List]
  )
}
