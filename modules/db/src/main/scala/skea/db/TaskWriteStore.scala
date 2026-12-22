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
import io.circe.syntax.*
import skea.core.*
import skea.shared.*

import java.time.{Instant, LocalDate}
import java.util.UUID

/** タスクの作成・更新・移動・削除（カスタムフィールドの値の検証を含む）。 */
trait TaskWriteStore extends TxStore {
  this: TaskStore =>

  // ---------------------------------------------------------------- 作成

  /**
   * タスクを作る。番号はプロジェクトの task_seq で採番する（行ロックで直列化）。
   * number を渡すと、その番号で作る（取り込みで元の課題キーの番号をそろえる. numbered を見る）。
   */
  def create(projectId: UUID,
             r: CreateTaskReq,
             descText: String,
             reporter: Option[UUID],
             start: Option[LocalDate],
             due: Option[LocalDate],
             inquiry: Boolean = false,
             number: Option[Long] = None): IO[Either[AppError, TaskCore]] = tx {
    val id = UUID.randomUUID()
    for {
      statusOk <- r.statusId.traverse(s =>
        sql"select exists(select 1 from status where id = $s and project_id = $projectId)".query[Boolean].unique
      )
      defaultStatus <- sql"""select id from status where project_id = $projectId
                             order by case category when 'todo' then 0 when 'in_progress' then 1 when 'waiting' then 2 else 3 end, position limit 1"""
        .query[UUID].option
      sprintOk <- r.sprintId.traverse(s =>
        sql"select exists(select 1 from sprint where id = $s and project_id = $projectId and state <> 'closed')".query[
          Boolean
        ].unique
      )
      parentOk <- r.parentId.traverse(p =>
        sql"select exists(select 1 from task where id = $p and project_id = $projectId and deleted_at is null)".query[
          Boolean
        ].unique
      )
      res <-
        if statusOk.contains(false) then fail(AppError(ErrorCode.TaskStatusNotInProject))
        else if sprintOk.contains(false) then fail(AppError(ErrorCode.TaskSprintNotFoundForAdd))
        else if parentOk.contains(false) then fail(AppError(ErrorCode.TaskParentNotFound))
        else
          (r.statusId.orElse(defaultStatus)) match {
            case None => fail(AppError(ErrorCode.TaskNoStatus))
            case Some(status) =>
              numbered(projectId, number).flatMap {
                case Left(e) => fail[TaskCore](e)
                case Right(seq) =>
                  for {
                    last <- sql"""select max(rank collate "C") from task where project_id = $projectId""".query[Option[
                      String
                    ]].unique
                    cat <- sql"select category from status where id = $status".query[String].unique
                    _ <-
                      sql"""insert into task (id, project_id, number, key, parent_id, title, description, description_text, status_id, sprint_id,
                             assignee_id, reporter_id, start_date, due_date, rank, resolved_at, priority, type, inquiry)
                           values ($id, $projectId, ${seq._1}, ${seq._2 + "-" +
                          seq._1}, ${r.parentId}, ${r.title.trim}, ${r.description},
                             $descText, $status, ${r.sprintId}, ${r.assigneeId}, $reporter, $start, $due,
                             ${FractionalIndex.after(last)}, ${Option.when(cat == StatusCategory.Done)(Instant.now())},
                             ${r.priority.filter(Priority.all.contains).getOrElse(Priority.Medium)},
                             ${r.taskType.filter(
                          TaskType.all.contains
                        ).getOrElse(TaskType.Task)}, $inquiry)""".update.run
                    _ <- r.labelIds.distinct.traverse_(l =>
                      sql"insert into task_label (task_id, label_id) select $id, id from label where id = $l and project_id = $projectId".update.run
                    )
                    _ <- (reporter.toList ++ r.assigneeId.toList).distinct.traverse_(u =>
                      sql"insert into task_watcher (task_id, user_id) values ($id, $u) on conflict do nothing".update.run
                    )
                    fe <- setFieldsC(
                      projectId,
                      id,
                      r.fields.toList.flatMap((k, v) => uuidOpt(k).map(_ -> Option(v).filterNot(_.isNull)))
                    )
                    res <- fe match {
                      case Left(e) => fail[TaskCore](e)
                      case Right(_) => coreC(id).map(_.toRight(AppError(ErrorCode.TaskNotFound)))
                    }
                  } yield res
              }
          }
    } yield res
  }

  /**
   * 作るタスクの番号とプロジェクトのキー（project の行をロックして直列化する）。number が無ければ task_seq の次.
   * number があれば、その番号（task_seq は大きいほうにする. 次の新しいタスクがその次の番号になるように）. 削除していないタスクが
   * その番号なら誤り. 削除したタスク（論理削除）がその番号なら、そのタスクの番号を負の数に、キーを「キー~ID の先頭」に付け替えて空ける.
   */
  private[db] def numbered(projectId: UUID, number: Option[Long]): ConnectionIO[Either[AppError, (Long, String)]] =
    number match {
      case None =>
        sql"update project set task_seq = task_seq + 1 where id = $projectId returning task_seq, key".query[(
          Long,
          String
        )]
          .unique.map(Right(_))
      case Some(n) if n < 1 =>
        (Left(AppError(ErrorCode.TaskNumberInvalid)): Either[AppError, (Long, String)]).pure[ConnectionIO]
      case Some(n) =>
        for {
          key <-
            sql"update project set task_seq = greatest(task_seq, $n) where id = $projectId returning key".query[String]
              .unique
          live <-
            sql"select exists(select 1 from task where project_id = $projectId and number = $n and deleted_at is null)"
              .query[Boolean].unique
          _ <- if live then ().pure[ConnectionIO]
          else
            sql"""update task set number = (select coalesce(min(number), 0) - 1 from task where project_id = $projectId and number < 0),
                    key = key || '~' || left(id::text, 8)
                  where project_id = $projectId and number = $n and deleted_at is not null""".update.run.void
        } yield Either.cond(!live, (n, key), AppError(ErrorCode.TaskNumberTaken, s"$key-$n はすでにあります"))
    }

  /** カスタムフィールドの値を検証して保存する（値が None なら削除）。 */
  private def setFieldsC(projectId: UUID,
                         taskId: UUID,
                         values: List[(UUID, Option[Json])]): ConnectionIO[Either[AppError, Unit]] =
    if values.isEmpty then ().asRight[AppError].pure[ConnectionIO]
    else
      sql"select id, kind, options, name from custom_field where project_id = $projectId".query[(
        UUID,
        String,
        Json,
        String
      )].to[List].flatMap { defs =>
        val byId = defs.map(d => d._1 -> d).toMap
        val checked = values.traverse {
          (fid, v) =>
            byId.get(fid) match {
              case None => Left(AppError(ErrorCode.TaskFieldNotInProject, s"フィールド $fid はこのプロジェクトのものではありません"))
              case Some((_, kind, opts, name)) =>
                val options = opts.as[List[String]].getOrElse(Nil)
                v match {
                  case None => Right(fid -> None)
                  case Some(j) =>
                    val ok = kind match {
                      case FieldKind.Text | FieldKind.Textarea => j.isString
                      case FieldKind.Url => j.asString.exists(x => x.isEmpty || FieldValues.url(x))
                      case FieldKind.DateTime => j.asString.exists(x => x.isEmpty || FieldValues.dateTime(x))
                      case FieldKind.Checkbox => j.as[List[String]].toOption.exists(_.forall(options.contains))
                      case _ => j.asString.exists(s => s.isEmpty || options.contains(s))
                    }
                    if ok then
                      Right(fid -> Some(j).filterNot(x => x.asString.contains("") || x.asArray.exists(_.isEmpty)))
                    else Left(AppError(ErrorCode.TaskFieldValueInvalid, s"フィールド「$name」の値が正しくありません"))
                }
            }
        }
        checked match {
          case Left(e) => fail(e)
          case Right(vs) =>
            vs.traverse_ {
              case (fid, None) =>
                sql"delete from task_field_value where task_id = $taskId and field_id = $fid".update.run
              case (fid, Some(j)) =>
                sql"""insert into task_field_value (task_id, field_id, value) values ($taskId, $fid, $j)
                                         on conflict (task_id, field_id) do update set value = excluded.value""".update.run
            }.map(_.asRight)
        }
      }

  // ---------------------------------------------------------------- 更新

  private def j[A: io.circe.Encoder](a: A): Json = a.asJson

  def update(id: UUID, ch: TaskChanges): IO[Either[AppError, UpdateResult]] = tx(updateC(id, ch))

  def updateC(id: UUID, ch: TaskChanges): ConnectionIO[Either[AppError, UpdateResult]] =
    (fr"select" ++ coreCols ++ fr"from task t where t.id = $id and t.deleted_at is null for update").query[
      TaskCore
    ].option.flatMap {
      case None => fail(AppError(ErrorCode.TaskNotFound))
      case Some(b) if ch.expectedVersion.exists(_ != b.version) =>
        fail(AppError(ErrorCode.TaskUpdateConflict))
      case Some(b) =>
        val pid = b.projectId
        def exists(q: Fragment) = q.query[Boolean].unique
        for {
          stOk <- ch.statusId.traverse(s =>
            exists(fr"select exists(select 1 from status where id = $s and project_id = $pid)")
          )
          spOk <- ch.sprintId.flatten.traverse(s =>
            exists(fr"select exists(select 1 from sprint where id = $s and project_id = $pid and state <> 'closed')")
          )
          paOk <- ch.parentId.flatten.traverse(p =>
            exists(
              fr"select exists(select 1 from task where id = $p and project_id = $pid and deleted_at is null)"
            ).flatMap { ok =>
              if !ok || p == id then false.pure[ConnectionIO] else descendantIdsC(id).map(ds => !ds.contains(p))
            }
          )
          lbOk <- ch.labelIds.traverse(ls =>
            sql"select count(*) from label where project_id = $pid and id = any(${ls.distinct.toArray})".query[
              Int
            ].unique.map(_ == ls.distinct.size)
          )
          res <-
            if stOk.contains(false) then fail(AppError(ErrorCode.TaskStatusNotInProject))
            else if spOk.contains(false) then fail(AppError(ErrorCode.TaskSprintNotFoundForMove))
            else if paOk.contains(false) then fail(AppError(ErrorCode.TaskParentInvalid))
            else if lbOk.contains(false) then fail(AppError(ErrorCode.TaskLabelNotInProject))
            else {
              val start = ch.startDate.getOrElse(b.startDate)
              val due = ch.dueDate.getOrElse(b.dueDate)
              if start.zip(due).exists((s, d) => s.isAfter(d))
              then fail(AppError(ErrorCode.TaskStartAfterDue))
              else applyC(b, ch)
            }
        } yield res
    }

  private def applyC(b: TaskCore, ch: TaskChanges): ConnectionIO[Either[AppError, UpdateResult]] = {
    val id = b.id
    for {
      newCat <- ch.statusId.filter(_ != b.statusId).traverse(s =>
        sql"select category from status where id = $s".query[String].unique
      )
      oldLabels <- sql"select label_id from task_label where task_id = $id".query[UUID].to[List]
      oldFields <-
        sql"select field_id, value from task_field_value where task_id = $id".query[(UUID, Json)].to[List].map(_.toMap)
      sets = List(
        ch.title.map(_.trim).filter(t => t.nonEmpty && t != b.title).map(v => fr"title = $v"),
        ch.description.map {
          case Some((d, t)) => fr"description = $d, description_text = $t"
          case None => fr"description = null, description_text = ''"
        },
        ch.statusId.filter(_ != b.statusId).map(v => fr"status_id = $v"),
        newCat.map(c =>
          if c == StatusCategory.Done then fr"resolved_at = coalesce(resolved_at, now())" else fr"resolved_at = null"
        ),
        ch.sprintId.filter(_ != b.sprintId).map(v => fr"sprint_id = $v"),
        ch.assigneeId.filter(_ != b.assigneeId).map(v => fr"assignee_id = $v"),
        ch.reporterId.filter(_ != b.reporterId).map(v => fr"reporter_id = $v"),
        ch.parentId.filter(_ != b.parentId).map(v => fr"parent_id = $v"),
        ch.startDate.filter(_ != b.startDate).map(v => fr"start_date = $v"),
        ch.dueDate.filter(_ != b.dueDate).map(v => fr"due_date = $v"),
        ch.rank.filter(_ != b.rank).map(v => fr"rank = $v"),
        ch.priority.filter(_ != b.priority).map(v => fr"priority = $v"),
        ch.taskType.filter(_ != b.taskType).map(v => fr"type = $v")
      ).flatten
      labelsChanged = ch.labelIds.exists(_.toSet != oldLabels.toSet)
      _ <-
      (sql"delete from task_label where task_id = $id".update.run *>
        ch.labelIds.getOrElse(Nil).distinct.traverse_(l =>
          sql"insert into task_label (task_id, label_id) values ($id, $l)".update.run
        ))
        .whenA(labelsChanged)
      changedFields = ch.fields.filter((k, v) => oldFields.get(k) != v)
      fe <- setFieldsC(b.projectId, id, changedFields.toList)
      res <- fe match {
        case Left(e) => fail[UpdateResult](e)
        case Right(_) =>
          val touched = sets.nonEmpty || labelsChanged || changedFields.nonEmpty
          for {
            _ <-
            (fr"update task" ++ Sql.set(sets ++ List(fr"version = version + 1", fr"updated_at = now()")) ++
              fr"where id = $id")
              .update.run.whenA(touched)
            a <- coreC(id).map(_.get)
          } yield {
            def c(name: String, from: Json, to: Json) = Option.when(from != to)(FieldChange(name, from, to))
            val changes = List(
              c("title", j(b.title), j(a.title)),
              Option.when(ch.description.isDefined && b.description != a.description)(FieldChange(
                "description",
                Json.Null,
                Json.Null
              )),
              c("statusId", j(b.statusId), j(a.statusId)),
              c("sprintId", j(b.sprintId), j(a.sprintId)),
              c("assigneeId", j(b.assigneeId), j(a.assigneeId)),
              c("reporterId", j(b.reporterId), j(a.reporterId)),
              c("parentId", j(b.parentId), j(a.parentId)),
              c("startDate", j(b.startDate.map(_.toString)), j(a.startDate.map(_.toString))),
              c("dueDate", j(b.dueDate.map(_.toString)), j(a.dueDate.map(_.toString))),
              c("priority", j(b.priority), j(a.priority)),
              c("taskType", j(b.taskType), j(a.taskType)),
              Option.when(labelsChanged)(FieldChange("labelIds", j(oldLabels), j(ch.labelIds.get.distinct)))
            ).flatten ++ changedFields.toList.map((k, v) =>
              FieldChange(s"fields.$k", oldFields.get(k).getOrElse(Json.Null), v.getOrElse(Json.Null))
            )
            Right(UpdateResult(b, a, changes))
          }
      }
    } yield res
  }

  /** カンバン・バックログでの移動（ステータス・スプリント・並び順）。 */
  def move(id: UUID, r: MoveTaskReq): IO[Either[AppError, UpdateResult]] = tx(
    coreC(id).flatMap {
      case None => fail(AppError(ErrorCode.TaskNotFound))
      case Some(b) =>
        val pid = b.projectId
        def rankOf(x: UUID) = sql"select rank from task where id = $x and project_id = $pid".query[String].option
        val rankC: ConnectionIO[Option[String]] = (r.afterId, r.beforeId) match {
          case (Some(a), Some(bf)) => (rankOf(a), rankOf(bf)).mapN((x, y) => Some(FractionalIndex.between(x, y)))
          case (Some(a), None) =>
            rankOf(a).flatMap(lo =>
              sql"""select min(rank collate "C") from task where project_id = $pid and id <> $id and rank collate "C" > ${lo.getOrElse(
                  ""
                )}"""
                .query[Option[String]].unique.map(hi => Some(FractionalIndex.between(lo, hi)))
            )
          case (None, Some(bf)) =>
            rankOf(bf).flatMap(hi =>
              sql"""select max(rank collate "C") from task where project_id = $pid and id <> $id and rank collate "C" < ${hi.getOrElse(
                  "~"
                )}"""
                .query[Option[String]].unique.map(lo => Some(FractionalIndex.between(lo, hi)))
            )
          case (None, None) => none[String].pure[ConnectionIO]
        }
        rankC.flatMap { rank =>
          updateC(
            id,
            TaskChanges(
              statusId = r.statusId,
              sprintId = if r.toBacklog.contains(true) then Some(None) else r.sprintId.map(Some(_)),
              rank = rank
            )
          )
        }
    }
  )

  /** タスクのラベル（一括でラベルを足す・外すとき） */
  def labelIdsOf(id: UUID): IO[List[UUID]] =
    tx(sql"select label_id from task_label where task_id = $id".query[UUID].to[List])

  /** タスクとサブタスクを論理削除し、削除したタスクの ID を返す。元に戻す手段は無いので、添付も消して S3 のキーを返す。 */
  def delete(id: UUID): IO[(List[UUID], List[String])] = tx(
    descendantIdsC(id).flatMap { ds =>
      val all = id :: ds
      sql"update task set deleted_at = now(), updated_at = now() where id = any(${all.toArray}) and deleted_at is null".update.run *>
        sql"delete from attachment where task_id = any(${all.toArray}) returning s3_key".query[String].to[List]
          .map(all -> _)
    }
  )
}
