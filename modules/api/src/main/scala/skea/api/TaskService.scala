package skea.api

import sbirds.shared.AppError

import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import skea.core.*
import skea.db.*
import skea.shared.*

import java.time.LocalDate
import java.util.UUID

/** タスクの操作（REST・MCP・自動化で共通）。権限の確認・変更履歴・通知・Webhook・自動化の起動まで行う。 */
final class TaskService(tasks: TaskStore,
                        projects: ProjectStore,
                        access: ProjectAccess,
                        hub: EventHub,
                        notifier: NotifyService,
                        files: Attachments,
                        pending: PendingUploads) {

  private def link(key: String) = s"/tasks/$key"

  /**
   * 担当者などは、そのプロジェクトを見られる人だけ。報告者（reporters）は、ヘルプデスクの"ユーザ"でもよい。
   * imported は取り込みで作った、ログインできない利用者（担当者・報告者のどちらにもしてよい）。
   */
  def peopleOk(projectId: UUID,
               ids: List[UUID],
               reporters: List[UUID] = Nil,
               imported: Set[UUID] = Set.empty): IO[Either[AppError, Unit]] = {
    val (ids2, reporters2) = (ids.filterNot(imported), reporters.filterNot(imported))
    if ids2.isEmpty && reporters2.isEmpty then IO.pure(Right(()))
    else
      (
        projects.audience(projectId),
        if reporters2.isEmpty then IO.pure(Nil) else projects.requesters(projectId)
      ).mapN { (a, rq) =>
        val members = a.map(_.id).toSet
        Either.cond(
          ids2.forall(members) && reporters2.forall(id => members(id) || rq.exists(_.id == id)),
          (),
          AppError(ErrorCode.TaskAssigneeNotMember)
        )
      }
  }

  private def needWrite(op: Op): Either[AppError, Unit] =
    Either.cond(op.s.canWrite, (), AppError(ErrorCode.ApiKeyReadOnly))

  // ---------------------------------------------------------------- 作成

  /**
   * タスクを作る。notify が false なら担当・メンションの通知を出さない（取り込み）。need は必要な権限（ヘルプデスクの問い合わせは Requester）。
   * imported は取り込みで作った、ログインできない利用者（担当者・報告者にしてよい）。
   * inquiry はヘルプデスクの問い合わせとして作ったもの（窓口・取り込み. エージェントが自分で作ったタスクと見分ける）。
   */
  def create(op: Op,
             projectId: UUID,
             r: CreateTaskReq,
             notify: Boolean = true,
             need: Role = Role.Edit,
             imported: Set[UUID] = Set.empty,
             inquiry: Boolean = false,
             number: Option[Long] = None,
             mentionDescription: Boolean = true): Res[TaskDto] =
    sbirds.observe.Telemetry.span(
      "task.create",
      "project.id" -> projectId.toString
    )(createImpl(op, projectId, r, notify, need, imported, inquiry, number, mentionDescription))
      .flatTap(res => IO.whenA(res.isRight)(sbirds.observe.Metrics.count("skea.tasks.created", "via" -> op.via)))

  private def createImpl(op: Op,
                         projectId: UUID,
                         r: CreateTaskReq,
                         notify: Boolean,
                         need: Role,
                         imported: Set[UUID],
                         inquiry: Boolean,
                         number: Option[Long],
                         mentionDescription: Boolean): Res[TaskDto] =
    (needWrite(op), Dates.parse(r.startDate, "開始日"), Dates.parse(r.dueDate, "期日")).tupled match {
      case Left(f) => IO.pure(Left(f))
      case Right(_) if r.title.trim.isEmpty => IO.pure(Left(AppError(ErrorCode.TaskTitleRequired)))
      case Right(_)
          if r.priority.exists(p => !Priority.all.contains(p)) || r.taskType.exists(t => !TaskType.all.contains(t)) =>
        IO.pure(Left(
          AppError(
            ErrorCode.TaskPriorityOrTypeInvalid,
            s"priority は ${Priority.all.mkString(" / ")}、taskType は ${TaskType.all.mkString(" / ")} です"
          )
        ))
      case Right((_, start, due))
          if start.zip(due).exists((s, d) => s.isAfter(d)) => IO.pure(Left(AppError(ErrorCode.TaskStartAfterDue)))
      case Right((_, start, due)) =>
        access.project(op.s, projectId, need).flatMap {
          case Left(f) => IO.pure(Left(f): Either[AppError, Unit])
          case Right(_) => peopleOk(projectId, r.assigneeId.toList, r.reporterId.toList, imported)
        }.flatMap {
          case Left(f) => IO.pure(Left(f))
          case Right(_) =>
            val desc = r.description.filter(d => RichText.valid(d) && !RichText.isBlank(d))
            val descText = desc.fold("")(RichText.toPlain)
            tasks.create(
              projectId,
              r.copy(description = desc),
              descText,
              Some(r.reporterId.getOrElse(op.userId)),
              start,
              due,
              inquiry,
              number
            ).flatMap {
              case Left(f) => IO.pure(Left(f))
              case Right(t) =>
                for {
                  _ <- hub.emit(
                    op,
                    projectId,
                    Some(t.id),
                    EventKind.TaskCreated,
                    Json.obj("title" -> t.title.asJson, "key" -> t.key.asJson)
                  )
                  _ <- t.assigneeId.filterNot(_ == op.userId).filter(_ => notify).traverse_(a =>
                    notifier.send(
                      NotificationKind.Assigned,
                      Set(a),
                      Some(op.userId),
                      projectId,
                      Some(t.id),
                      None,
                      s"${t.key} の担当になりました",
                      t.title,
                      link(t.key),
                      mail = taskMail(t)
                    )
                  )
                  _ <- desc.filter(_ => notify && mentionDescription).traverse_(d =>
                    mentioned(projectId, d, groups = need != Role.Requester).flatMap(m => mention(op, t, None, m, "説明"))
                  )
                  dto <- tasks.dto(t.id)
                } yield dto.toRight(AppError(ErrorCode.TaskNotFound))
            }
        }
    }

  // ---------------------------------------------------------------- 更新

  /** JSON の更新内容（TaskPatch のキーだけ）を TaskChanges にする。 */
  def parsePatch(j: Json): Either[AppError, TaskChanges] = {
    val c = j.hcursor
    def has(k: String) = c.downField(k).succeeded
    def optUuid(k: String): Either[AppError, Option[Option[UUID]]] =
      if !has(k) then Right(None)
      else
        c.downField(k).focus.filterNot(_.isNull) match {
          case None => Right(Some(None))
          case Some(v) =>
            v.asString.flatMap(uuidOpt).toRight(AppError(ErrorCode.TaskPatchIdInvalid, s"$k が UUID ではありません")).map(u =>
              Some(Some(u))
            )
        }
    def optDate(k: String, what: String): Either[AppError, Option[Option[LocalDate]]] =
      if !has(k) then Right(None)
      else Dates.parse(c.get[Option[String]](k).toOption.flatten, what).map(Some(_))
    for {
      title <- if has("title") then
        c.get[String]("title").left.map(_ => AppError(ErrorCode.TaskPatchTitleNotString)).flatMap(t =>
          if t.trim.isEmpty then Left(AppError(ErrorCode.TaskTitleRequired)) else Right(Some(t))
        )
      else Right(None)
      desc <- parseDescription(c.downField("description").focus, has("description"))
      status <- optUuid("statusId").flatMap {
        case Some(None) => Left(AppError(ErrorCode.TaskStatusRequired))
        case other => Right(other.flatten)
      }
      sprint <- optUuid("sprintId")
      assignee <- optUuid("assigneeId")
      reporter <- optUuid("reporterId")
      parent <- optUuid("parentId")
      start <- optDate("startDate", "開始日")
      due <- optDate("dueDate", "期日")
      priority <- if !has("priority") then Right(None)
      else
        c.get[String]("priority").toOption.flatMap(Priority.parse).map(Some(_))
          .toRight(AppError(ErrorCode.TaskPriorityInvalid, s"priority は ${Priority.all.mkString(" / ")} です"))
      taskType <- if !has("taskType") then Right(None)
      else
        c.get[String]("taskType").toOption.flatMap(TaskType.parse).map(Some(_))
          .toRight(AppError(ErrorCode.TaskTypeInvalid, s"taskType は ${TaskType.all.mkString(" / ")} です"))
      labels <- if !has("labelIds") then Right(None)
      else
        c.get[List[String]]("labelIds").left.map(_ => AppError(ErrorCode.TaskLabelIdsNotArray))
          .flatMap(_.traverse(s =>
            uuidOpt(s).toRight(AppError(ErrorCode.TaskLabelIdInvalid, s"ラベル $s が UUID ではありません"))
          )).map(Some(_))
      fields <- if !has("fields") then Right(Map.empty[UUID, Option[Json]])
      else
        c.downField("fields").as[Map[String, Json]].left.map(_ => AppError(ErrorCode.TaskFieldsNotObject))
          .flatMap(_.toList.traverse((k, v) =>
            uuidOpt(k).toRight(AppError(ErrorCode.TaskFieldIdInvalid, s"フィールド $k が UUID ではありません")).map(_ ->
              Option(v).filterNot(_.isNull))
          ))
          .map(_.toMap)
      version = c.get[Int]("version").toOption
    } yield TaskChanges(
      title = title,
      description = desc.map(_.map(d => d -> RichText.toPlain(d))),
      statusId = status,
      sprintId = sprint,
      assigneeId = assignee,
      reporterId = reporter,
      parentId = parent,
      priority = priority,
      taskType = taskType,
      startDate = start,
      dueDate = due,
      labelIds = labels,
      fields = fields,
      expectedVersion = version
    )
  }

  private def parseDescription(v: Option[Json], present: Boolean): Either[AppError, Option[Option[Json]]] =
    if !present then Right(None)
    else
      v.filterNot(_.isNull) match {
        case None => Right(Some(None))
        case Some(d) if d.isString =>
          Right(Some(Some(RichText.fromMarkdown(d.asString.get)).filterNot(RichText.isBlank)))
        case Some(d) if RichText.valid(d) => Right(Some(Some(d).filterNot(RichText.isBlank)))
        case _ => Left(AppError(ErrorCode.TaskDescriptionInvalid))
      }

  /** mentionable を渡すと、説明のメンションはその人へのものだけを通知し、まとめてのメンションは無視する（窓口からの編集）。 */
  def update(op: Op, task: TaskCore, ch: TaskChanges, mentionable: Option[Set[UUID]] = None): Res[TaskDto] =
    needWrite(op) match {
      case Left(f) => IO.pure(Left(f))
      case Right(_) => peopleOk(
          task.projectId,
          ch.assigneeId.flatten.filterNot(task.assigneeId.contains).toList,
          ch.reporterId.flatten.filterNot(task.reporterId.contains).toList
        ).flatMap {
          case Left(f) => IO.pure(Left(f))
          case Right(_) => tasks.update(task.id, ch)
        }.flatMap {
          case Left(f) => IO.pure(Left(f))
          case Right(r) =>
            afterUpdate(op, r, mentionable).flatMap(_ =>
              tasks.dto(task.id).map(_.toRight(AppError(ErrorCode.TaskNotFound)))
            )
        }
    }

  def move(op: Op, task: TaskCore, r: MoveTaskReq): Res[TaskDto] =
    needWrite(op) match {
      case Left(f) => IO.pure(Left(f))
      case Right(_) => tasks.move(task.id, r).flatMap {
          case Left(f) => IO.pure(Left(f))
          case Right(u) =>
            afterUpdate(op, u).flatMap(_ => tasks.dto(task.id).map(_.toRight(AppError(ErrorCode.TaskNotFound))))
        }
    }

  // ---------------------------------------------------------------- 別のプロジェクトへの移動

  /** 移す先を編集できるかを確かめ、担当者にできる人と参加している人を引く。 */
  private def transferTo[A](op: Op, dest: UUID)(f: TaskTransferStore.People => Res[A]): Res[A] =
    needWrite(op) match {
      case Left(e) => IO.pure(Left(e))
      case Right(_) => access.project(op.s, dest, Role.Edit).flatMap {
          case Left(e) => IO.pure(Left(e))
          case Right(_) => projects.find(dest).flatMap {
              case None => IO.pure(Left(AppError(ErrorCode.ProjectNotFound)))
              case Some(p) if p.archived => IO.pure(Left(AppError(ErrorCode.TaskTransferArchived)))
              case Some(_) =>
                (projects.audience(dest), projects.requesters(dest)).flatMapN { (a, rq) =>
                  val agents = a.map(_.id).toSet
                  f(TaskTransferStore.People(agents, agents ++ rq.map(_.id)))
                }
            }
        }
    }

  def transferPreview(op: Op, task: TaskCore, dest: UUID): Res[TransferPreviewDto] =
    transferTo(op, dest)(tasks.transferPreview(task.id, dest, _))

  /** 別のプロジェクトへ移す（サブタスクも）。元と先の両方のプロジェクトに履歴・Webhook を出し、ウォッチしている人に知らせる。 */
  def transfer(op: Op, task: TaskCore, r: TransferTaskReq): Res[TaskDto] =
    transferTo(op, r.projectId)(tasks.transfer(task.id, r.projectId, r.statusId, r.version, _)).flatMap {
      case Left(e) => IO.pure(Left(e))
      case Right(res) =>
        val a = res.after
        for {
          _ <- hub.emit(
            op,
            res.before.projectId,
            None,
            EventKind.TaskTransferred,
            Json.obj(
              "taskId" -> a.id.asJson,
              "from" -> res.before.key.asJson,
              "title" -> a.title.asJson,
              "moved" -> res.moved.map(_.id).asJson
            )
          )
          _ <- res.moved.traverse_(m =>
            hub.emit(
              op,
              a.projectId,
              Some(m.id),
              EventKind.TaskTransferred,
              Json.obj(
                "from" -> m.from.asJson,
                "to" -> m.to.asJson,
                // 引き継げなかったフィールドの値は、後から見られるように履歴に残す
                "lost" -> m.lost.map(v => Json.obj("name" -> v.name.asJson, "value" -> v.value)).asJson
              )
            )
          )
          watchers <- tasks.watchers(a.id)
          _ <- notifier.send(
            NotificationKind.Updated,
            watchers.toSet,
            Some(op.userId),
            a.projectId,
            Some(a.id),
            None,
            s"${res.before.key} が別のプロジェクトに移り、${a.key} になりました",
            a.title,
            link(a.key),
            mail = taskMail(a)
          )
          dto <- tasks.dto(a.id)
        } yield dto.toRight(AppError(ErrorCode.TaskNotFound))
    }

  /** 変更履歴・通知・Webhook・自動化。並び順だけの変更は履歴に残さない。 */
  private def afterUpdate(op: Op, r: UpdateResult, mentionable: Option[Set[UUID]] = None): IO[Unit] = {
    val a = r.after
    if r.changes.isEmpty then
      // 並び順だけが変わった（他の人の画面のカンバンを更新するため、軽い履歴を残す）
      IO.whenA(r.before.rank != a.rank)(tasks.event(
        a.projectId,
        Some(a.id),
        Some(op.userId),
        op.via,
        "task.ranked",
        Json.obj()
      ).void)
    else {
      val detail = Json.obj("changes" ->
        Json.fromValues(r.changes.map(c => Json.obj("field" -> c.field.asJson, "from" -> c.from, "to" -> c.to))))
      for {
        statuses <- projects.statuses(a.projectId)
        sname = (id: UUID) => statuses.find(_.id == id).map(_.name).getOrElse("")
        _ <- hub.emit(op, a.projectId, Some(a.id), EventKind.TaskUpdated, detail)
        statusChanged = r.before.statusId != a.statusId
        toCategory = statuses.find(_.id == a.statusId).map(_.category)
        _ <- IO.whenA(statusChanged)(hub.emit(
          op,
          a.projectId,
          Some(a.id),
          EventKind.StatusChanged,
          Json.obj(
            "from" -> sname(r.before.statusId).asJson,
            "to" -> sname(a.statusId).asJson,
            "fromCategory" -> statuses.find(_.id == r.before.statusId).map(_.category).asJson,
            "toCategory" -> toCategory.asJson
          )
        ).void *>
          sbirds.observe.Metrics.count(
            "skea.tasks.status_changed",
            "to" -> toCategory.getOrElse(""),
            "via" -> op.via
          ) *>
          IO.whenA(toCategory.contains("done"))(sbirds.observe.Metrics.count("skea.tasks.completed", "via" -> op.via)))
        watchers <- tasks.watchers(a.id)
        _ <- a.assigneeId.filter(_ => r.before.assigneeId != a.assigneeId).traverse_ { u =>
          tasks.watch(a.id, u) *> notifier.send(
            NotificationKind.Assigned,
            Set(u),
            Some(op.userId),
            a.projectId,
            Some(a.id),
            None,
            s"${a.key} の担当になりました",
            a.title,
            link(a.key),
            mail = taskMail(a)
          )
        }
        names = r.changes.map(c => TaskPatch.label(c.field)).distinct.mkString("・")
        described <- describe(r, sname)
        mail = taskMail(a).copy(changes = described)
        _ <- (if statusChanged then
                notifier.send(
                  NotificationKind.Status,
                  watchers.toSet,
                  Some(op.userId),
                  a.projectId,
                  Some(a.id),
                  None,
                  s"${a.key} が「${sname(a.statusId)}」になりました",
                  a.title,
                  link(a.key),
                  mailDelay = 60,
                  dedupe = Some(s"task:${a.id}"),
                  mail = mail
                )
              else
                notifier.send(
                  NotificationKind.Updated,
                  watchers.toSet -- a.assigneeId.filter(_ => r.before.assigneeId != a.assigneeId).toSet,
                  Some(op.userId),
                  a.projectId,
                  Some(a.id),
                  None,
                  s"${a.key} が更新されました（$names）",
                  a.title,
                  link(a.key),
                  mailDelay = 300,
                  dedupe = Some(s"task:${a.id}"),
                  mail = mail
                )
        )
        _ <- r.changes.find(_.field == "description").traverse_ { _ =>
          (
            a.description.fold(IO.pure(Set.empty[UUID]))(mentioned(a.projectId, _, mentionable.isEmpty)),
            r.before.description.fold(IO.pure(Set.empty[UUID]))(mentioned(a.projectId, _, mentionable.isEmpty))
          ).tupled.flatMap((newM, oldM) =>
            mention(op, a, None, mentionable.fold(newM)(newM.intersect) -- oldM, "説明")
          )
        }
      } yield ()
    }
  }

  /**
   * メンションされた人（グループ・役割へのメンションは、そのプロジェクトを閲覧できる所属者に広げる）。
   * groups が false なら、まとめてのメンションは無視する（ヘルプデスクの窓口から書いた本文）。
   */
  private def mentioned(projectId: UUID, doc: Json, groups: Boolean = true): IO[Set[UUID]] =
    RichText.groupMentions(doc).filter(_ => groups).toList.flatTraverse { k =>
      if k.startsWith("g:") then
        uuidOpt(k.drop(2)).fold(IO.pure(List.empty[UUID]))(g => projects.groupMembers(projectId, g))
      else projects.usersWithRole(projectId, k.drop(2))
    }.map(_.toSet ++ RichText.mentions(doc))

  /**
   * 説明のメンションを、allowed の人にだけ通知する（まとめてのメンションは無視. 窓口の"ユーザ"が問い合わせを作ったとき、
   * 共有を付けた後に、見られる人と許されたエージェントにだけ出す）。
   */
  def mentionInDescription(op: Op, t: TaskCore, desc: Json, allowed: Set[UUID]): IO[Unit] =
    mentioned(t.projectId, desc, groups = false).flatMap(m => mention(op, t, None, m.intersect(allowed), "説明"))

  private def mention(op: Op,
                      t: TaskCore,
                      commentId: Option[UUID],
                      ids: Set[UUID],
                      where: String,
                      internal: Boolean = false,
                      quote: Option[String] = None): IO[Unit] =
    IO.whenA(ids.nonEmpty)(
      notifier.send(
        NotificationKind.Mention,
        ids,
        Some(op.userId),
        t.projectId,
        Some(t.id),
        commentId,
        s"${t.key} の${where}でメンションされました",
        t.title,
        link(t.key) + commentId.fold("")(c => s"#comment-$c"),
        internal = internal,
        mail = taskMail(t).copy(quote = quote)
      )
    )

  /** 通知のメールに出すタスク（キーと題名）. */
  private def taskMail(t: TaskCore): NotifyMail.Extra = NotifyMail.Extra(Some(t.key), Some(t.title))

  /**
   * 変更の前後を、通知のメールに出す文字にする（ID は名前に、説明は文字だけに）.
   * 見つからない ID（消した人・スプリントなど）は「（不明）」と出す.
   */
  private def describe(r: UpdateResult, statusName: UUID => String): IO[List[NotifyMail.Change]] = {
    def uuids(j: Json): List[UUID] =
      j.asString.flatMap(uuidOpt).toList ++ j.asArray.toList.flatten.flatMap(_.asString.flatMap(uuidOpt))
    def ids(f: String): Set[UUID] = r.changes.filter(_.field == f).flatMap(c => uuids(c.from) ++ uuids(c.to)).toSet
    def has(p: String => Boolean) = r.changes.exists(c => p(c.field))
    val pid = r.after.projectId
    for {
      people <- notifier.names(ids("assigneeId") ++ ids("reporterId"))
      labels <- if has(_ == "labelIds") then projects.labels(pid).map(_.map(l => l.id -> l.name).toMap)
      else IO.pure(Map.empty[UUID, String])
      sprints <- ids("sprintId").toList.traverse(projects.sprint).map(_.flatten.map(s => s.id -> s.name).toMap)
      parents <-
        ids("parentId").toList.traverse(tasks.core).map(_.flatten.map(t => t.id -> s"${t.key} ${t.title}").toMap)
      fields <- if has(_.startsWith("fields.")) then projects.fields(pid).map(_.map(f => f.id.toString -> f.name).toMap)
      else IO.pure(Map.empty[String, String])
    } yield r.changes.map { c =>
      def named(m: Map[UUID, String])(j: Json) = uuids(j).map(id => m.getOrElse(id, "（不明）")).mkString("、")
      def str(f: String => String)(j: Json) = j.asString.fold("")(f)
      val show: Json => String = c.field match {
        case "statusId" => j => uuids(j).map(statusName).mkString
        case "assigneeId" | "reporterId" => named(people)
        case "labelIds" => named(labels)
        case "sprintId" => named(sprints)
        case "parentId" => named(parents)
        case "priority" => str(Priority.label)
        case "taskType" => str(TaskType.label)
        case _ => TaskService.plainJson
      }
      c.field match {
        case "description" =>
          def plain(d: Option[Json]) = d.fold("")(RichText.toPlain)
          NotifyMail.Change(c.field, TaskPatch.label(c.field), plain(r.before.description), plain(r.after.description))
        case f if f.startsWith("fields.") =>
          NotifyMail.Change(f, fields.getOrElse(f.stripPrefix("fields."), TaskPatch.label(f)), show(c.from), show(c.to))
        case f => NotifyMail.Change(f, TaskPatch.label(f), show(c.from), show(c.to))
      }
    }
  }

  /**
   * コメントの編集を、ウォッチしている人に知らせる（前後の本文をメールに出す. メンションした人は除く）.
   * 書いてから CommentEditQuiet の間の編集は、画面内の通知を出さず、まだ送っていないメールの本文だけを直す.
   */
  private def notifyCommentEdit(op: Op, task: TaskCore, old: CommentDto, doc: Json, mentionedNow: Set[UUID]): IO[Unit] =
    tasks.watchers(task.id).flatMap { watchers =>
      val (before, after) = (RichText.toPlain(old.body), RichText.toPlain(doc))
      val fresh = old.createdAt.isAfter(java.time.Instant.now().minus(TaskService.CommentEditQuiet))
      IO.whenA(before != after)(notifier.send(
        NotificationKind.Comment,
        watchers.toSet -- mentionedNow,
        Some(op.userId),
        task.projectId,
        Some(task.id),
        Some(old.id),
        s"${task.key} の${if old.internal then "内部コメント" else "コメント"}が編集されました",
        after.take(300),
        link(task.key) + s"#comment-${old.id}",
        mailDelay = 300,
        dedupe = Some(s"comment:${old.id}"),
        internal = old.internal,
        mail = taskMail(task).copy(
          changes = List(NotifyMail.Change("comment", "コメント", before, after)),
          inApp = !fresh
        )
      ))
    }

  def delete(op: Op, task: TaskCore): Res[Unit] =
    needWrite(op) match {
      case Left(f) => IO.pure(Left(f))
      case Right(_) =>
        tasks.delete(task.id).flatMap { (ids, keys) =>
          files.remove(keys) *> hub.emit(
            op,
            task.projectId,
            None,
            EventKind.TaskDeleted,
            Json.obj(
              "taskId" -> task.id.asJson,
              "key" -> task.key.asJson,
              "title" -> task.title.asJson,
              "deleted" -> ids.asJson
            )
          ).as(Right(()))
        }
    }

  // ---------------------------------------------------------------- コメント

  /**
   * コメントを追加する。internal は内部コメント（ヘルプデスクのエージェントだけに見え、"ユーザ"には通知しない）。
   * 送信する前に貼ったファイル（一時置き場）は、ここでタスクの添付にする（内部コメントなら内部の添付）。
   * 公開のコメントに貼った内部の添付は公開にする（エージェントが書いたときだけ. "ユーザ"が URL を書いても公開にしない）。groupMentions が false なら、まとめてのメンションは無視する（窓口からの返信）。
   * mentionable を渡すと、その人へのメンションだけを通知する（窓口の"ユーザ"がメンションできる人）。
   * as・at は作成者・日時の指定（移行. 管理者だけ）、notify が false なら出来事・通知・メンションを出さない。
   */
  def addComment(op: Op,
                 task: TaskCore,
                 body: Json,
                 internal: Boolean = false,
                 groupMentions: Boolean = true,
                 mentionable: Option[Set[UUID]] = None,
                 as: Option[UUID] = None,
                 at: Option[java.time.Instant] = None,
                 notify: Boolean = true): Res[CommentDto] = {
    val written = if body.isString then RichText.fromMarkdown(body.asString.get) else body
    if !RichText.valid(written) || RichText.isBlank(written) then
      IO.pure(Left(AppError(ErrorCode.CommentRequired)))
    else if !op.s.canWrite then IO.pure(Left(AppError(ErrorCode.ApiKeyReadOnly)))
    else
      withFiles(op, task, written, None, internal, notify)(doc =>
        for {
          c <- sbirds.observe.Telemetry.span(
            "comment.add",
            "task.id" -> task.id.toString
          )(tasks.addComment(task.id, Some(as.getOrElse(op.userId)), doc, RichText.toPlain(doc), op.via, internal, at))
          _ <-
            tasks.publishAttachments(task.id, RichText.attachmentRefs(doc)).unlessA(internal || mentionable.isDefined)
          _ <- sbirds.observe.Metrics.count("skea.comments.added", "via" -> op.via, "internal" -> internal.toString)
          _ <- IO.whenA(notify)(notifyComment(op, task, c, doc, internal, groupMentions, mentionable))
        } yield Right(c)
      )
  }

  /** 本文に貼った、送信する前のファイル（一時置き場）をタスクの添付にし、URL を直した本文で f を行う. */
  private def withFiles[A](op: Op,
                           task: TaskCore,
                           doc: Json,
                           before: Option[Json],
                           internal: Boolean,
                           notify: Boolean = true)(f: Json => Res[A]): Res[A] =
    pending.adoptComment(doc, op.userId, task, before).flatMap {
      case Left(e) => IO.pure(Left(e))
      case Right((d, ids)) =>
        pending.attach(ids, op.userId, task.id, internal)
          .flatMap(_.traverse_((id, name) => files.added(op, task, id, name)).whenA(notify)) *> f(d)
    }

  /** コメントの出来事・通知・メンション. */
  private def notifyComment(op: Op,
                            task: TaskCore,
                            c: CommentDto,
                            doc: Json,
                            internal: Boolean,
                            groupMentions: Boolean,
                            mentionable: Option[Set[UUID]]): IO[Unit] =
    for {
      _ <- hub.emit(
        op,
        task.projectId,
        Some(task.id),
        EventKind.CommentAdded,
        Json.obj(
          "commentId" -> c.id.asJson,
          "text" -> RichText.toPlain(doc).take(500).asJson,
          "internal" -> internal.asJson
        )
      )
      _ <- tasks.watch(task.id, op.userId).whenA(op.s.isSession)
      watchers <- tasks.watchers(task.id)
      ms <- mentioned(task.projectId, doc, groupMentions).map(m => mentionable.fold(m)(m.intersect))
      plain = RichText.toPlain(doc)
      _ <- mention(op, task, Some(c.id), ms, if internal then "内部コメント" else "コメント", internal, Some(plain))
      _ <- notifier.send(
        NotificationKind.Comment,
        watchers.toSet -- ms,
        Some(op.userId),
        task.projectId,
        Some(task.id),
        Some(c.id),
        s"${task.key} に${if internal then "内部コメント" else "コメント"}がありました",
        plain.take(300),
        link(task.key) + s"#comment-${c.id}",
        mailDelay = 60,
        dedupe = Some(s"comment:${c.id}"),
        internal = internal,
        mail = taskMail(task).copy(quote = Some(plain))
      )
    } yield ()

  /**
   * 自分のコメントを編集する（プロジェクトの設定で許しているとき. システム管理者は、ほかの人のものも設定によらずできる）。
   * role は op の人のプロジェクトでの権限。groupMentions・mentionable は addComment と同じ（窓口からの編集）。
   */
  def updateComment(op: Op,
                    task: TaskCore,
                    commentId: UUID,
                    body: Json,
                    role: Role,
                    groupMentions: Boolean = true,
                    mentionable: Option[Set[UUID]] = None): Res[CommentDto] = {
    val written = if body.isString then RichText.fromMarkdown(body.asString.get) else body
    (tasks.comment(commentId), projects.commentRules(task.projectId)).tupled.flatMap {
      case (None, _) => IO.pure(Left(AppError(ErrorCode.CommentNotFound)))
      case (Some(old), _) if !old.author.exists(_.id == op.userId) && !op.s.canAdmin =>
        IO.pure(Left(AppError(ErrorCode.CommentEditNotOwner)))
      case (_, rules) if !rules.canEdit(role) && !op.s.canAdmin =>
        IO.pure(Left(AppError(ErrorCode.CommentEditNotAllowed)))
      case _ if !RichText.valid(written) || RichText.isBlank(written) =>
        IO.pure(Left(AppError(ErrorCode.CommentRequired)))
      case (Some(old), _) =>
        withFiles(op, task, written, Some(old.body), old.internal)(doc =>
          for {
            _ <- tasks.updateComment(commentId, doc, RichText.toPlain(doc))
            _ <- tasks.publishAttachments(task.id, RichText.attachmentRefs(doc)).unlessA(old.internal ||
              mentionable.isDefined)
            _ <- hub.emit(
              op,
              task.projectId,
              Some(task.id),
              EventKind.CommentUpdated,
              Json.obj("commentId" -> commentId.asJson)
            )
            now <- mentioned(task.projectId, doc, groupMentions).map(m => mentionable.fold(m)(m.intersect))
            before <- mentioned(task.projectId, old.body, groupMentions)
            _ <- mention(op, task, Some(commentId), now -- before, "コメント", old.internal, Some(RichText.toPlain(doc)))
            _ <- notifyCommentEdit(op, task, old, doc, now -- before)
            c <- tasks.comment(commentId)
          } yield c.toRight(AppError(ErrorCode.CommentNotFound))
        )
    }
  }

  /**
   * コメントを内部にする・公開にする（ヘルプデスクで、窓口の"ユーザ"に見せるか. 編集できるエージェントなら、ほかの人のものも）。
   * 本文に貼った添付もそろえる。"ユーザ"への通知はしない。
   */
  def setCommentInternal(op: Op, task: TaskCore, c: CommentDto, internal: Boolean): Res[CommentDto] =
    if !op.s.canWrite then IO.pure(Left(AppError(ErrorCode.ApiKeyReadOnly)))
    else if c.internal == internal then IO.pure(Right(c))
    else
      tasks.setCommentInternal(task.id, c.id, internal, RichText.attachmentRefs(c.body)) *>
        hub.emit(
          op,
          task.projectId,
          Some(task.id),
          EventKind.CommentUpdated,
          Json.obj("commentId" -> c.id.asJson, "internal" -> internal.asJson)
        ) *> tasks.comment(c.id).map(_.toRight(AppError(ErrorCode.CommentNotFound)))

  /** 自分のコメントを削除する（プロジェクトの設定で許しているとき. プロジェクトの管理者は、ほかの人のものも設定によらずできる）。 */
  def deleteComment(op: Op, task: TaskCore, commentId: UUID, role: Role): Res[Unit] =
    (tasks.comment(commentId), projects.commentRules(task.projectId)).tupled.flatMap {
      case (None, _) => IO.pure(Left(AppError(ErrorCode.CommentNotFound)))
      case (Some(old), _) if !old.author.exists(_.id == op.userId) && role < Role.Admin =>
        IO.pure(Left(AppError(ErrorCode.CommentDeleteNotOwner)))
      case (_, rules) if !rules.canDelete(role) && role < Role.Admin =>
        IO.pure(Left(AppError(ErrorCode.CommentDeleteNotAllowed)))
      case _ =>
        tasks.deleteComment(commentId) *>
          hub.emit(
            op,
            task.projectId,
            Some(task.id),
            EventKind.CommentDeleted,
            Json.obj("commentId" -> commentId.asJson)
          ).as(Right(()))
    }

  // ---------------------------------------------------------------- 作業時間

  def addWorklog(op: Op, task: TaskCore, r: WorklogReq): Res[WorklogDto] =
    Dates.parse(Some(r.workDate), "作業日") match {
      case Left(f) => IO.pure(Left(f))
      case Right(_) if r.minutes <= 0 || r.minutes > 24 * 60 =>
        IO.pure(Left(AppError(ErrorCode.WorklogMinutesInvalid)))
      // 作業日を省くと、記録した人のタイムゾーンでの今日
      case Right(date) =>
        val d = date.getOrElse(op.today)
        for {
          w <- tasks.addWorklog(task.id, op.userId, d, r.minutes, r.note.getOrElse("").trim)
          _ <- hub.emit(
            op,
            task.projectId,
            Some(task.id),
            EventKind.WorklogAdded,
            Json.obj("worklogId" -> w.id.asJson, "minutes" -> r.minutes.asJson, "workDate" -> d.toString.asJson)
          )
          _ <- sbirds.observe.Metrics.count("skea.worklogs.added", "via" -> op.via) *>
            sbirds.observe.Metrics.add("skea.worklogs.minutes", r.minutes.toLong)
        } yield Right(w)
    }

  // ---------------------------------------------------------------- 一括

  /**
   * 一括更新（編集できるタスクだけ. 更新した数を返す）. add・remove はラベルを足す・外す（タスクごとに今のラベルに対して）.
   * patch に labelIds があれば、それを先に当てる.
   */
  def bulk(op: Op, ids: List[UUID], patch: Json, add: List[UUID] = Nil, remove: List[UUID] = Nil): Res[Int] =
    parsePatch(patch) match {
      case Left(f) => IO.pure(Left(f))
      case Right(ch) =>
        editable(op, ids).flatMap(_.traverse { t =>
          val labels =
            if add.isEmpty && remove.isEmpty then IO.pure(ch.labelIds)
            else
              ch.labelIds.fold(tasks.labelIdsOf(t.id))(IO.pure).map(cur =>
                Some((cur ++ add).distinct.filterNot(remove.contains))
              )
          labels.flatMap { ls =>
            val c = ch.copy(expectedVersion = None, labelIds = ls)
            if c.isEmpty then IO.pure(0) else update(op, t, c).map(_.fold(_ => 0, _ => 1))
          }
        }).map(n => Right(n.sum))
    }

  /** ids のうち編集できるタスク（権限はプロジェクトごとに 1 回だけ確かめる）。 */
  private def editable(op: Op, ids: List[UUID]): IO[List[TaskCore]] =
    ids.distinct.traverse(tasks.core).map(_.flatten).flatMap { ts =>
      ts.map(_.projectId).distinct.traverse(pid => access.project(op.s, pid, Role.Edit).map(pid -> _.isRight))
        .map(ok => ts.filter(t => ok.toMap.getOrElse(t.projectId, false)))
    }

  /** 一括削除（編集できるタスクだけ. 子タスクも消える. 消した数（選んだタスクのうち）を返す）. */
  def bulkDelete(op: Op, ids: List[UUID]): Res[Int] =
    // 親と一緒に消えた子は数えない（消す直前に読み直す）
    editable(op, ids).flatMap(_.traverse(t =>
      tasks.core(t.id).flatMap(_.fold(IO.pure(0))(c => delete(op, c).map(_.fold(_ => 0, _ => 1))))
    )).map(n => Right(n.sum))
}

object TaskService {

  /** 書いてすぐの編集（打ち間違いの直しなど）として、画面内の通知を出さない間. */
  val CommentEditQuiet: java.time.Duration = java.time.Duration.ofMinutes(10)

  /** カスタムフィールドなどの値（JSON）を、通知のメールに出す文字にする. */
  def plainJson(j: Json): String =
    j.fold(
      "",
      b => if b then "はい" else "いいえ",
      n => n.toString,
      s => s,
      a => a.map(plainJson).filter(_.nonEmpty).mkString("、"),
      o => o.toList.map((k, v) => s"$k: ${plainJson(v)}").mkString("、")
    )
}
