package skea.db

import sbirds.db.*
import sbirds.shared.AppError

import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import skea.core.*
import skea.shared.*

import java.time.Instant
import java.util.UUID

/** タスクどうし・人とのつながり（ウォッチャー・リンク・依存関係）。 */
trait TaskRelationStore extends TxStore {
  this: TaskStore =>

  // ---------------------------------------------------------------- ウォッチャー

  def watch(taskId: UUID, userId: UUID): IO[Unit] = tx(
    sql"insert into task_watcher (task_id, user_id) values ($taskId, $userId) on conflict do nothing".update.run.void
  )

  def unwatch(taskId: UUID, userId: UUID): IO[Unit] =
    tx(sql"delete from task_watcher where task_id = $taskId and user_id = $userId".update.run.void)

  def watchers(taskId: UUID): IO[List[UUID]] =
    tx(sql"select user_id from task_watcher where task_id = $taskId".query[UUID].to[List])

  // ---------------------------------------------------------------- リンク

  /** 自分から張ったリンクと、相手から張られたリンク（種類を逆にする）。 */
  def linksC(taskId: UUID): ConnectionIO[List[TaskLinkDto]] =
    sql"""select l.id, l.kind, l.task_id = $taskId, t.id, t.key, t.title, s.name, s.category, l.url, l.title, l.created_at
          from task_link l
          left join task t on t.id = (case when l.task_id = $taskId then l.target_task_id else l.task_id end) and t.deleted_at is null
          left join status s on s.id = t.status_id
          where (l.task_id = $taskId or l.target_task_id = $taskId) and (l.target_task_id is null or t.id is not null)
          order by l.created_at"""
      .query[(UUID, String, Boolean, Option[TaskRef], Option[String], String, Instant)]
      .map((id, kind, mine, ref, url, title, at) =>
        TaskLinkDto(id, if mine then kind else LinkKind.inverse(kind), ref, url, title, at)
      )
      .to[List]

  def addLink(taskId: UUID,
              kind: String,
              target: Option[UUID],
              url: Option[String],
              title: String,
              by: UUID): IO[UUID] = tx {
    val id = UUID.randomUUID()
    sql"""insert into task_link (id, task_id, kind, target_task_id, url, title, created_by)
          values ($id, $taskId, $kind, $target, $url, $title, $by)""".update.run.as(id)
  }

  /** 同じ相手・同じ種類のリンクがすでにあるか（向きも見る）。 */
  def hasLink(taskId: UUID, kind: String, target: UUID): IO[Boolean] = tx(
    sql"select exists(select 1 from task_link where task_id = $taskId and kind = $kind and target_task_id = $target)"
      .query[Boolean].unique
  )

  /** リンクを消す（どちらの側からでも）。 */
  def deleteLink(taskId: UUID, linkId: UUID): IO[Boolean] = tx(
    sql"delete from task_link where id = $linkId and (task_id = $taskId or target_task_id = $taskId)".update.run.map(_ >
      0)
  )

  // ---------------------------------------------------------------- 依存関係（ガント）

  /** 依存関係を追加する（循環するなら拒否）。 */
  def addDependency(pred: UUID, succ: UUID, kind: String): IO[Either[AppError, Unit]] = tx(
    if pred == succ then fail(AppError(ErrorCode.TaskDependsOnSelf))
    else
      // union で重複を除く（union all だと、分かれて合流する依存が重なったときに行が倍々に増える）
      sql"""with recursive chain(id) as (
              select successor_id from task_dependency where predecessor_id = $succ
              union select d.successor_id from task_dependency d join chain c on d.predecessor_id = c.id)
            select exists(select 1 from chain where id = $pred)""".query[Boolean].unique.flatMap { cyc =>
        if cyc then fail(AppError(ErrorCode.TaskDependencyCycle))
        else
          sql"""insert into task_dependency (predecessor_id, successor_id, kind) values ($pred, $succ, $kind)
                on conflict (predecessor_id, successor_id) do update set kind = excluded.kind""".update.run.as(Right(
            ()
          ))
      }
  )

  def deleteDependency(pred: UUID, succ: UUID): IO[Boolean] =
    tx(sql"delete from task_dependency where predecessor_id = $pred and successor_id = $succ".update.run.map(_ > 0))
}
