package skea.db

import sbirds.db.*

import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import skea.shared.*

import java.time.LocalDate
import java.util.UUID

/** タスクの作業時間。 */
trait TaskWorklogStore extends TxStore {
  this: TaskStore =>

  // ---------------------------------------------------------------- 作業時間

  private val worklogSelect =
    fr"""select w.id, w.task_id, t.key, t.title, t.project_id, u.id, u.name, u.avatar_url, w.work_date::text, w.minutes, w.note, w.created_at
         from worklog w join task t on t.id = w.task_id join app_user u on u.id = w.user_id"""

  def worklogs(taskId: UUID): IO[List[WorklogDto]] = tx((worklogSelect ++
    fr"where w.task_id = $taskId order by w.work_date desc, w.created_at desc").query[WorklogDto].to[List])

  def worklog(id: UUID): IO[Option[WorklogDto]] = tx((worklogSelect ++ fr"where w.id = $id").query[WorklogDto].option)

  def addWorklog(taskId: UUID, userId: UUID, date: LocalDate, minutes: Int, note: String): IO[WorklogDto] = tx {
    val id = UUID.randomUUID()
    sql"insert into worklog (id, task_id, user_id, work_date, minutes, note) values ($id, $taskId, $userId, $date, $minutes, $note)".update.run *>
      (worklogSelect ++ fr"where w.id = $id").query[WorklogDto].unique
  }

  def updateWorklog(id: UUID, date: LocalDate, minutes: Int, note: String): IO[Unit] =
    tx(sql"update worklog set work_date = $date, minutes = $minutes, note = $note where id = $id".update.run.void)

  def deleteWorklog(id: UUID): IO[Unit] = tx(sql"delete from worklog where id = $id".update.run.void)

  /** 作業時間の一覧（日次の表）。projectIds は見られるプロジェクトに絞って渡すこと。 */
  def worklogReport(from: LocalDate,
                    to: LocalDate,
                    projectIds: List[UUID],
                    userId: Option[UUID]): IO[List[WorklogDto]] = tx(
    (worklogSelect ++
      fr"where w.work_date between $from and $to and t.project_id = any(${projectIds.toArray}) and t.deleted_at is null" ++
      userId.fold(
        Fragment.empty
      )(u => fr"and w.user_id = $u") ++ fr"order by w.work_date, u.name, t.key").query[WorklogDto].to[List]
  )
}
