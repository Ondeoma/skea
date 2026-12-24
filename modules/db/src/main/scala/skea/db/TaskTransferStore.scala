package skea.db

import sbirds.shared.FractionalIndex
import sbirds.db.*
import sbirds.shared.AppError

import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import doobie.postgres.circe.jsonb.implicits.*
import io.circe.Json
import skea.core.*
import skea.shared.*

import java.util.UUID

/**
 * タスクを別のプロジェクトへ移す（サブタスクも一緒に）。タスクの ID は変わらないので、コメント・添付・リンク・作業時間・履歴はそのまま付いてくる。
 * プロジェクトごとのもの（ステータス・ラベル・カスタムフィールド）は、移す先の同じ名前のものに付け替える。
 * ふつうのプロジェクトから窓口（ヘルプデスク）へ移すときは、それまでのコメントと添付をすべて内部にする（後から 1 つずつ公開にできる）。
 */
trait TaskTransferStore extends TxStore {
  this: TaskStore =>

  import TaskTransferStore.*

  /** 移すと何が変わるか（移す前の確認）。 */
  def transferPreview(id: UUID, dest: UUID, people: People): IO[Either[AppError, TransferPreviewDto]] = tx(
    coreC(id).flatMap {
      case None => fail(AppError(ErrorCode.TaskNotFound))
      case Some(t) => planC(t, dest, people).flatMap {
          case Left(e) => fail(e)
          case Right(p) =>
            val ids = p.rows.map(_.id).toArray
            for {
              names <-
                sql"select name from app_user where id = any(${p.lostAssignees.toArray}) order by name".query[String]
                  .to[List]
              deps <-
                sql"""select count(*) from task_dependency
                      where (predecessor_id = any($ids)) <> (successor_id = any($ids))""".query[Int].unique
              watchers <- sql"""select count(distinct user_id) from task_watcher
                                where task_id = any($ids) and user_id <> all(${people.members.toArray})""".query[
                Int
              ].unique
              shares <- sql"""select count(*) from task_share where task_id = any($ids)
                              and (group_id is not null or user_id <> all(${people.members.toArray}))""".query[
                Int
              ].unique
              hidden <- sql"""select (select count(*) from comment
                                      where task_id = any($ids) and not internal and deleted_at is null)
                                   + (select count(*) from attachment where task_id = any($ids) and not internal)
                              where ${entersHelpdesk(t.projectId, dest)}""".query[Int].option
            } yield Right(TransferPreviewDto(
              p.rows.size - 1,
              p.statusOf(p.rows.head),
              p.newLabels.map(_._1),
              p.values.filter(_.dest.isEmpty).map(_.name).distinct,
              names,
              t.parentId.isDefined,
              deps,
              watchers,
              shares,
              hidden.getOrElse(0)
            ))
        }
    }
  )

  /** 移す。status は移したタスク（サブタスクは除く）のステータス。省くと、同じ名前か同じ区分のもの。 */
  def transfer(id: UUID,
               dest: UUID,
               status: Option[UUID],
               expectedVersion: Option[Int],
               people: People): IO[Either[AppError, TransferResult]] = tx(
    // 木の行をロックしてから読む（ID の順にそろえて、同時の移動で待ち合わないようにする）
    descendantIdsC(id).flatMap(ds =>
      sql"select id from task where id = any(${(id :: ds).toArray}) order by id for update".query[UUID].to[List]
    ) *> coreC(id).flatMap {
      case None => fail(AppError(ErrorCode.TaskNotFound))
      case Some(t) if expectedVersion.exists(_ != t.version) => fail(AppError(ErrorCode.TaskUpdateConflict))
      case Some(t) => planC(t, dest, people).flatMap {
          case Left(e) => fail(e)
          case Right(p) if status.exists(s => !p.statuses.exists(_.id == s)) =>
            fail(AppError(ErrorCode.TaskStatusNotInProject))
          case Right(p) => applyTransferC(t, dest, status, people, p).map(Right(_))
        }
    }
  )

  private def planC(t: TaskCore, dest: UUID, people: People): ConnectionIO[Either[AppError, Plan]] =
    if t.projectId == dest then
      (Left(AppError(ErrorCode.TaskTransferSameProject)): Either[AppError, Plan]).pure[ConnectionIO]
    else
      for {
        ds <- descendantIdsC(t.id)
        rows <-
          sql"""select t.id, t.key, t.number, s.name, s.category, t.assignee_id from task t join status s on s.id = t.status_id
                      where t.id = any(${(t.id ::
              ds).toArray}) and t.deleted_at is null order by (t.id = ${t.id}) desc, t.number"""
            .query[Row].to[List]
        ids = rows.map(_.id).toArray
        statuses <-
          sql"select id, name, category from status where project_id = $dest order by position".query[Status].to[List]
        labels <- sql"""select l.name, min(l.color) from task_label tl join label l on l.id = tl.label_id
                        where tl.task_id = any($ids) and not exists(
                          select 1 from label d where d.project_id = $dest and d.name = l.name)
                        group by l.name order by l.name""".query[(String, String)].to[List]
        values <-
          sql"""select v.task_id, f.name, f.kind, v.value from task_field_value v join custom_field f on f.id = v.field_id
                        where v.task_id = any($ids) order by f.position, f.name""".query[(UUID, String, String, Json)]
            .to[List]
        defs <-
          sql"select id, name, kind, options from custom_field where project_id = $dest".query[(
            UUID,
            String,
            String,
            Json
          )].to[List]
      } yield
        if statuses.isEmpty then Left(AppError(ErrorCode.TaskNoStatus))
        else
          Right(Plan(
            rows,
            statuses,
            labels,
            values.map { (tid, name, kind, v) =>
              val d = defs.find((_, n, k, opts) =>
                n == name && k == kind && (!FieldKind.hasOptions(k) || fits(v, opts.as[List[String]].getOrElse(Nil)))
              )
              Value(tid, name, v, d.map(_._1))
            },
            rows.flatMap(_.assignee).distinct.filterNot(people.assignable)
          ))

  private def applyTransferC(t: TaskCore,
                             dest: UUID,
                             status: Option[UUID],
                             people: People,
                             p: Plan): ConnectionIO[TransferResult] = {
    val ids = p.rows.map(_.id).toArray
    val members = people.members.toArray
    for {
      // 付け替える先のラベルを用意してから、名前で付け替える
      _ <- p.newLabels.traverse_((n, c) =>
        sql"""insert into label (id, project_id, name, color) values (${UUID.randomUUID()}, $dest, $n, $c)
              on conflict (project_id, name) do nothing""".update.run
      )
      _ <- sql"""insert into task_label (task_id, label_id)
                 select tl.task_id, d.id from task_label tl join label l on l.id = tl.label_id
                   join label d on d.project_id = $dest and d.name = l.name
                 where tl.task_id = any($ids) on conflict do nothing""".update.run
      _ <- sql"""delete from task_label tl using label l
                 where l.id = tl.label_id and l.project_id <> $dest and tl.task_id = any($ids)""".update.run
      _ <- sql"delete from task_field_value where task_id = any($ids)".update.run
      _ <- p.values.traverse_(v =>
        v.dest.traverse_(f =>
          sql"insert into task_field_value (task_id, field_id, value) values (${v.taskId}, $f, ${v.value})".update.run
        )
      )
      moved <- p.rows.traverse(r =>
        moveOneC(r, t, dest, status.filter(_ => r.id == t.id).getOrElse(p.statusOf(r)), people)
          .map(k => Moved(r.id, r.key, k, p.values.filter(v => v.taskId == r.id && v.dest.isEmpty)))
      )
      // 移さないタスクとの依存関係（依存関係は同じプロジェクトの中だけ）
      _ <- sql"delete from task_dependency where (predecessor_id = any($ids)) <> (successor_id = any($ids))".update.run
      // 移す先を見られない人と、元のプロジェクトの"ユーザ"のグループへの共有を外す
      _ <- sql"delete from task_watcher where task_id = any($ids) and user_id <> all($members)".update.run
      _ <-
        sql"delete from task_share where task_id = any($ids) and (group_id is not null or user_id <> all($members))".update
          .run
      _ <- sql"delete from notification where task_id = any($ids) and user_id <> all($members)".update.run
      _ <- sql"update notification set project_id = $dest where task_id = any($ids)".update.run
      _ <- sql"update task_event set project_id = $dest where task_id = any($ids)".update.run
      // 窓口の"ユーザ"に、社内だけのつもりで書いたものが見えないように
      _ <- sql"""update comment set internal = true
                 where task_id = any($ids) and not internal and ${entersHelpdesk(t.projectId, dest)}""".update.run
      _ <- sql"""update attachment set internal = true
                 where task_id = any($ids) and not internal and ${entersHelpdesk(t.projectId, dest)}""".update.run
      // 元のプロジェクトの自動化で、まだ動いていないもの
      _ <- sql"delete from automation_queue where task_id = any($ids) and done_at is null".update.run
      after <- coreC(t.id).map(_.get)
    } yield TransferResult(t, after, moved)
  }

  /** 1 件を移し、新しいキーを返す。前にそのプロジェクトにいたタスクは、空いていれば前のキーに戻す。 */
  private def moveOneC(r: Row, root: TaskCore, dest: UUID, status: UUID, people: People): ConnectionIO[String] =
    for {
      _ <- sql"""insert into task_key_alias (key, task_id, project_id, number)
                 values (${r.key}, ${r.id}, ${root.projectId}, ${r.number})
                 on conflict (key) do update set task_id = excluded.task_id, project_id = excluded.project_id,
                   number = excluded.number, created_at = now()""".update.run
      before <- sql"select number from task_key_alias where task_id = ${r.id} and project_id = $dest".query[Long].option
      again <- before.flatTraverse(n => numbered(dest, Some(n)).map(_.toOption))
      seq <- again.fold(numbered(dest, None).flatMap(_.liftTo[ConnectionIO]))(_.pure[ConnectionIO])
      key = s"${seq._2}-${seq._1}"
      _ <- sql"delete from task_key_alias where key = $key and task_id = ${r.id}".update.run
      last <- sql"""select max(rank collate "C") from task where project_id = $dest""".query[Option[String]].unique
      // スプリントは外す（スプリントを自動で管理する窓口では、DB のトリガーがアクティブスプリントに入れる）
      _ <-
        sql"""update task set project_id = $dest, number = ${seq._1}, key = $key, status_id = $status, sprint_id = null,
                   parent_id = case when id = ${root.id} then null else parent_id end,
                   assignee_id = ${r.assignee.filter(people.assignable)}, rank = ${FractionalIndex.after(last)},
                   resolved_at = case when (select category from status where id = $status) = 'done'
                                 then coalesce(resolved_at, now()) end,
                   inquiry = inquiry and (select helpdesk from project where id = $dest),
                   version = version + 1, updated_at = now()
                 where id = ${r.id}""".update.run
    } yield key
}

object TaskTransferStore {

  /** ふつうのプロジェクトから窓口へ移すか（窓口どうしなら、すでに相手に見えていたものはそのまま）. */
  private def entersHelpdesk(from: UUID, dest: UUID): Fragment =
    fr0"(exists(select 1 from project where id = $dest and helpdesk) and not exists(select 1 from project where id = $from and helpdesk))"

  /** 移す先の人. assignable は担当者にできる人、members は"ユーザ"も含めて参加している人. */
  final case class People(assignable: Set[UUID], members: Set[UUID])

  /** 移したタスク 1 件（前のキーと新しいキー、引き継げなかったフィールドの値）. */
  final case class Moved(id: UUID, from: String, to: String, lost: List[Value])
  final case class TransferResult(before: TaskCore, after: TaskCore, moved: List[Moved])

  /** フィールドの値. dest は移す先のフィールド（引き継げなければ None）. */
  final case class Value(taskId: UUID, name: String, value: Json, dest: Option[UUID])

  final case class Status(id: UUID, name: String, category: String)

  private[db] final case class Row(id: UUID,
                                   key: String,
                                   number: Long,
                                   status: String,
                                   category: String,
                                   assignee: Option[UUID])

  /** rows は、先頭が移すタスク、続きがサブタスク. newLabels は移す先に無いラベル（名前・色）. */
  private[db] final case class Plan(rows: List[Row],
                                    statuses: List[Status],
                                    newLabels: List[(String, String)],
                                    values: List[Value],
                                    lostAssignees: List[UUID]) {
    def statusOf(r: Row): UUID = matchStatus(r.status, r.category, statuses).id
  }

  /** 移す先のステータス: 同じ名前、無ければ同じ区分の最初、それも無ければ先頭（statuses は空でないこと）. */
  def matchStatus(name: String, category: String, statuses: List[Status]): Status =
    statuses.find(_.name.trim.equalsIgnoreCase(name.trim))
      .orElse(statuses.find(_.category == category))
      .getOrElse(statuses.head)

  /** 選んだ値が、移す先の選択肢にすべてあるか. */
  def fits(v: Json, options: List[String]): Boolean =
    v.asString.map(List(_)).orElse(v.as[List[String]].toOption).exists(_.forall(options.contains))
}
