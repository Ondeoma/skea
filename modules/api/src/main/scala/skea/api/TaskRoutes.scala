package skea.api

import sbirds.shared.AppError

import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import skea.core.*
import skea.db.*
import skea.shared.*

import java.util.UUID

/** タスクと、それに付くもの。 */
final class TaskRoutes(tasks: TaskStore,
                       users: UserStore,
                       activity: ActivityStore,
                       integ: IntegrationStore,
                       svc: TaskService,
                       hub: EventHub,
                       automation: AutomationEngine,
                       files: Attachments,
                       reactions: CommentReactions,
                       val sessions: SessionAuth,
                       val access: ProjectAccess,
                       cfg: ApiConfig) extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "tasks" / id => getTask(req, id)
    case req @ PATCH -> Root / "api" / "tasks" / id => patchTask(req, id)
    case req @ DELETE -> Root / "api" / "tasks" / id => deleteTask(req, id)
    case req @ POST -> Root / "api" / "tasks" / id / "move" => postTaskMove(req, id)
    case req @ GET -> Root / "api" / "tasks" / id / "transfer" => getTaskTransfer(req, id)
    case req @ POST -> Root / "api" / "tasks" / id / "transfer" => postTaskTransfer(req, id)
    case req @ POST -> Root / "api" / "tasks" / "bulk" => postTasksBulk(req)
    case req @ POST -> Root / "api" / "tasks" / "bulk-delete" => postTasksBulkDelete(req)
    case req @ POST -> Root / "api" / "tasks" / "lookup" => postTasksLookup(req)
    case req @ GET -> Root / "api" / "tasks" / id / "history" => getTaskHistory(req, id)
    case req @ POST -> Root / "api" / "tasks" / id / "watch" => postTaskWatch(req, id)
    case req @ DELETE -> Root / "api" / "tasks" / id / "watch" => deleteTaskWatch(req, id)
    case req @ POST -> Root / "api" / "tasks" / id / "watchers" => postTaskWatchers(req, id)
    case req @ DELETE -> Root / "api" / "tasks" / id / "watchers" / UuidVar(uid) => deleteTaskWatcher(req, uid, id)
    case req @ GET -> Root / "api" / "tasks" / id / "links" => getTaskLinks(req, id)
    case req @ POST -> Root / "api" / "tasks" / id / "links" => postTaskLinks(req, id)
    case req @ DELETE -> Root / "api" / "tasks" / id / "links" / UuidVar(lid) => deleteTaskLink(req, lid, id)
    case req @ POST -> Root / "api" / "tasks" / id / "dependencies" => postTaskDependencies(req, id)
    case req @ DELETE -> Root / "api" / "tasks" / id / "dependencies" / UuidVar(pred) =>
      deleteTaskDependency(req, pred, id)
    case req @ GET -> Root / "api" / "tasks" / id / "worklogs" => getTaskWorklogs(req, id)
    case req @ POST -> Root / "api" / "tasks" / id / "worklogs" => postTaskWorklogs(req, id)
    case req @ PUT -> Root / "api" / "worklogs" / UuidVar(wid) => putWorklog(req, wid)
    case req @ DELETE -> Root / "api" / "worklogs" / UuidVar(wid) => deleteWorklog(req, wid)
    case req @ GET -> Root / "api" / "tasks" / id / "comments" => getTaskComments(req, id)
    case req @ POST -> Root / "api" / "tasks" / id / "comments" => postTaskComments(req, id)
    case req @ POST -> Root / "api" / "comments" / UuidVar(cid) / "reactions" => postCommentReactions(req, cid)
    case req @ DELETE -> Root / "api" / "comments" / UuidVar(cid) / "reactions" => deleteCommentReactions(req, cid)
    case req @ GET -> Root / "api" / "tasks" / id / "draft" => getTaskDraft(req, id)
    case req @ PUT -> Root / "api" / "tasks" / id / "draft" => putTaskDraft(req, id)
    case req @ DELETE -> Root / "api" / "tasks" / id / "draft" => deleteTaskDraft(req, id)
    case req @ PUT -> Root / "api" / "comments" / UuidVar(cid) => putComment(req, cid)
    case req @ PUT -> Root / "api" / "comments" / UuidVar(cid) / "internal" => putCommentInternal(req, cid)
    case req @ DELETE -> Root / "api" / "comments" / UuidVar(cid) => deleteComment(req, cid)
    case req @ GET -> Root / "api" / "tasks" / id / "attachments" => getTaskAttachments(req, id)
    case req @ POST -> Root / "api" / "tasks" / id / "attachments" => postTaskAttachments(req, id)
    case req @ GET -> Root / "api" / "attachments" / UuidVar(aid) => getAttachment(req, aid)
    case req @ PUT -> Root / "api" / "attachments" / UuidVar(aid) / "internal" => putAttachmentInternal(req, aid)
    case req @ DELETE -> Root / "api" / "attachments" / UuidVar(aid) => deleteAttachment(req, aid)
    case req @ GET -> Root / "api" / "tasks" / id / "automations" => getTaskAutomations(req, id)
    case req @ POST -> Root / "api" / "tasks" / id / "automations" / UuidVar(rid) / "run" =>
      postTaskAutomationRun(req, rid, id)
  }

  /** 見られないプロジェクトのタスクへのリンクは返さない（タイトルなどが漏れないように. 権限はまとめて引く）。 */
  private def visibleLinks(s: AuthSession, ls: List[TaskLinkDto]): IO[List[TaskLinkDto]] = {
    val targets = ls.flatMap(_.target.map(_.id))
    if targets.isEmpty then IO.pure(ls)
    else
      (tasks.projectsOf(targets), access.visibleProjects(s)).tupled.map((owner, vis) =>
        ls.filter(_.target.forall(r => owner.get(r.id).exists(vis.contains)))
      )
  }

  private def detail(s: AuthSession, t: TaskCore, role: Role): IO[Response[IO]] =
    tasks.detail(t.id).flatMap {
      case None => err(ErrorCode.TaskNotFound)
      case Some(d) =>
        (activity.markTaskRead(s.user.id, t.id).whenA(s.isSession) *> visibleLinks(s, d.links)).flatMap(links =>
          Ok(TaskDetailDto(
            d.task,
            d.core.description,
            d.core.description.fold("")(RichText.toHtml),
            d.ancestors,
            d.subtasks,
            d.watchers,
            d.watchers.exists(_.id == s.user.id),
            links,
            d.predecessors,
            d.successors,
            d.fields,
            d.commits,
            d.attachments,
            role.asString,
            d.latestEventId,
            d.pulls,
            d.branches
          ))
        )
    }

  /** リアクションを付ける・外す（閲覧できる人なら付けられる）。 */
  private def reaction(req: Request[IO], cid: UUID, on: Boolean): IO[Response[IO]] =
    authed(req)(s =>
      tasks.commentAuthor(cid).flatMap {
        case None => err(ErrorCode.CommentNotFound)
        case Some((tid, _)) => respond(access.task(s, tid.toString, Role.View))((t, _) =>
            reactionEmoji(req, on).flatMap(e => respond(reactions.react(s, t, cid, e, on))(Ok(_)))
          )
      }
    )

  private def getTask(req: Request[IO], id: String): IO[Response[IO]] =
    withTask(req, id, Role.View)(detail)

  private def patchTask(req: Request[IO], id: String): IO[Response[IO]] =
    withTask(req, id, Role.Edit)((s, t, _) =>
      body[Json](req)(j =>
        svc.parsePatch(j) match {
          case Left(f) => fail(f)
          case Right(ch) => respond(svc.update(Op(s), t, ch))(Ok(_))
        }
      )
    )

  private def deleteTask(req: Request[IO], id: String): IO[Response[IO]] =
    withTask(req, id, Role.Edit)((s, t, _) => respond(svc.delete(Op(s), t))(_ => NoContent()))

  private def postTaskMove(req: Request[IO], id: String): IO[Response[IO]] =
    withTask(req, id, Role.Edit)((s, t, _) => body[MoveTaskReq](req)(r => respond(svc.move(Op(s), t, r))(Ok(_))))

  private def getTaskTransfer(req: Request[IO], id: String): IO[Response[IO]] =
    withTask(req, id, Role.Edit)((s, t, _) =>
      param(req, "projectId").flatMap(uuidOpt) match {
        case None => err(ErrorCode.ProjectNotFound)
        case Some(pid) => respond(svc.transferPreview(Op(s), t, pid))(Ok(_))
      }
    )

  private def postTaskTransfer(req: Request[IO], id: String): IO[Response[IO]] =
    withTask(req, id, Role.Edit)((s, t, _) =>
      body[TransferTaskReq](req)(r => respond(svc.transfer(Op(s), t, r))(Ok(_)))
    )

  private def postTasksBulk(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s =>
      body[BulkUpdateReq](req)(r =>
        if r.taskIds.size > 500 then err(ErrorCode.TaskBulkTooMany)
        else if r.taskIds.isEmpty then err(ErrorCode.TaskBulkEmpty)
        else
          respond(svc.bulk(Op(s), r.taskIds, r.patch, r.addLabelIds, r.removeLabelIds))(n =>
            Ok(Json.obj("updated" -> n.asJson))
          )
      )
    )

  private def postTasksBulkDelete(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s =>
      body[BulkDeleteReq](req)(r =>
        if r.taskIds.size > 500 then err(ErrorCode.TaskBulkTooMany)
        else if r.taskIds.isEmpty then err(ErrorCode.TaskBulkEmpty)
        else respond(svc.bulkDelete(Op(s), r.taskIds))(n => Ok(Json.obj("deleted" -> n.asJson)))
      )
    )

  /** タスクIDのタイトル・種類・状態（本文のリンクと、外部のサービスから）. 無いもの・見られないものは返さない. */
  private def postTasksLookup(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s =>
      body[Json](req) { j =>
        val keys = j.hcursor.get[List[String]]("keys").getOrElse(Nil).map(_.trim.toUpperCase)
          .filter(TaskKeys.parse(_).isDefined).distinct
        if keys.size > 100 then err(ErrorCode.OAuthKeysTooMany)
        else
          (access.visibleProjects(s), tasks.lookup(keys)).tupled.flatMap { (vis, rows) =>
            // 範囲を絞った API キーでは、そのプロジェクトのタスクだけ
            val allowed = s.via match {
              case AuthVia.ApiKey(_, _, Some(ps), _) => vis.intersect(ps.toSet)
              case _ => vis
            }
            Ok(TaskLookupResult(rows.collect { case (p, t) if allowed(p) => t }))
          }
      }
    )

  private def getTaskHistory(req: Request[IO], id: String): IO[Response[IO]] =
    withTask(req, id, Role.View)((_, t, _) => tasks.history(t.id, intParam(req, "limit", 100, 500)).flatMap(Ok(_)))

  private def postTaskWatch(req: Request[IO], id: String): IO[Response[IO]] =
    withTask(req, id, Role.View)((s, t, _) => tasks.watch(t.id, s.user.id) *> NoContent())

  private def deleteTaskWatch(req: Request[IO], id: String): IO[Response[IO]] =
    withTask(req, id, Role.View)((s, t, _) => tasks.unwatch(t.id, s.user.id) *> NoContent())

  private def postTaskWatchers(req: Request[IO], id: String): IO[Response[IO]] =
    withTask(req, id, Role.Edit)((_, t, _) =>
      body[Json](req)(j =>
        j.hcursor.get[UUID]("userId").toOption match {
          case None => err(ErrorCode.TaskWatcherUserIdRequired)
          case Some(u) => respond(svc.peopleOk(t.projectId, List(u)))(_ => tasks.watch(t.id, u) *> NoContent())
        }
      )
    )

  private def deleteTaskWatcher(req: Request[IO], uid: UUID, id: String): IO[Response[IO]] =
    withTask(req, id, Role.Edit)((_, t, _) => tasks.unwatch(t.id, uid) *> NoContent())

  private def getTaskLinks(req: Request[IO], id: String): IO[Response[IO]] =
    withTask(req, id, Role.View)((s, t, _) => tasks.links(t.id).flatMap(visibleLinks(s, _)).flatMap(Ok(_)))

  private def postTaskLinks(req: Request[IO], id: String): IO[Response[IO]] =
    withTask(req, id, Role.Edit)((s, t, _) =>
      body[CreateLinkReq](req) { r =>
        (r.targetKey.map(_.trim).filter(_.nonEmpty), r.url.map(_.trim).filter(_.nonEmpty)) match {
          case (Some(k), _) =>
            if !LinkKind.taskKinds.contains(r.kind) then
              err(ErrorCode.TaskLinkKindInvalid, s"リンクの種類は ${LinkKind.taskKinds.mkString(" / ")} です")
            else
              respond(access.task(s, k, Role.View)) {
                (target, _) =>
                  if target.id == t.id then err(ErrorCode.TaskLinkSelf)
                  else
                    tasks.addLink(t.id, r.kind, Some(target.id), None, "", s.user.id).flatMap(lid =>
                      hub.touched(
                        Op(s),
                        t,
                        "links",
                        "link" -> Json.obj("kind" -> r.kind.asJson, "key" -> target.key.asJson)
                      ) *>
                        Created(Json.obj("id" -> lid.asJson))
                    )
              }
          case (None, Some(u)) =>
            RichText.safeUrl(u).filter(x => x.startsWith("http")) match {
              case None => err(ErrorCode.UrlSchemeInvalid)
              case Some(url) =>
                tasks.addLink(
                  t.id,
                  LinkKind.Web,
                  None,
                  Some(url),
                  r.title.map(_.trim).filter(_.nonEmpty).getOrElse(url),
                  s.user.id
                ).flatMap(lid =>
                  hub.touched(Op(s), t, "links") *>
                    Created(Json.obj("id" -> lid.asJson))
                )
            }
          case _ => err(ErrorCode.TaskLinkTargetRequired)
        }
      }
    )

  private def deleteTaskLink(req: Request[IO], lid: UUID, id: String): IO[Response[IO]] =
    withTask(req, id, Role.Edit)((s, t, _) =>
      tasks.deleteLink(t.id, lid).flatMap {
        case true => hub.touched(Op(s), t, "links") *> NoContent()
        case false => err(ErrorCode.TaskLinkNotFound)
      }
    )

  private def postTaskDependencies(req: Request[IO], id: String): IO[Response[IO]] =
    withTask(req, id, Role.Edit)((s, t, _) =>
      body[CreateDependencyReq](req)(r =>
        respond(access.task(s, r.predecessorKey, Role.View)) {
          (pred, _) =>
            {
              val kind = r.kind.filter(Set("fs", "ss", "ff", "sf")).getOrElse("fs")
              if pred.projectId != t.projectId then err(ErrorCode.TaskDependencyCrossProject)
              else
                tasks.addDependency(pred.id, t.id, kind).flatMap(_.fold(
                  fail,
                  _ =>
                    hub.touched(Op(s), t, "dependencies", "predecessor" -> pred.key.asJson) *> NoContent()
                ))
            }
        }
      )
    )

  private def deleteTaskDependency(req: Request[IO], pred: UUID, id: String): IO[Response[IO]] =
    withTask(req, id, Role.Edit)((s, t, _) =>
      tasks.deleteDependency(pred, t.id).flatMap {
        case true => hub.touched(Op(s), t, "dependencies") *> NoContent()
        case false => err(ErrorCode.TaskDependencyNotFound)
      }
    )

  private def getTaskWorklogs(req: Request[IO], id: String): IO[Response[IO]] =
    withTask(req, id, Role.View)((_, t, _) => tasks.worklogs(t.id).flatMap(Ok(_)))

  private def postTaskWorklogs(req: Request[IO], id: String): IO[Response[IO]] =
    withTask(req, id, Role.Edit)((s, t, _) =>
      body[WorklogReq](req)(r => respond(svc.addWorklog(Op(s), t, r))(Created(_)))
    )

  private def putWorklog(req: Request[IO], wid: UUID): IO[Response[IO]] =
    authed(req)(s =>
      tasks.worklog(wid).flatMap {
        case None => err(ErrorCode.WorklogNotFound)
        case Some(w) =>
          respond(access.project(s, w.projectId, Role.Edit)) { role =>
            if w.user.id != s.user.id && role < Role.Admin then err(ErrorCode.WorklogEditNotOwner)
            else
              body[WorklogReq](req)(r =>
                Dates.parse(Some(r.workDate), "作業日") match {
                  case Right(Some(d)) if r.minutes > 0 && r.minutes <= 24 * 60 =>
                    tasks.updateWorklog(wid, d, r.minutes, r.note.getOrElse("").trim) *>
                      hub.emit(
                        Op(s),
                        w.projectId,
                        Some(w.taskId),
                        "worklog.updated",
                        Json.obj("worklogId" -> wid.asJson)
                      ) *> NoContent()
                  case Left(f) => fail(f)
                  case _ => err(ErrorCode.WorklogInputInvalid)
                }
              )
          }
      }
    )

  private def deleteWorklog(req: Request[IO], wid: UUID): IO[Response[IO]] =
    authed(req)(s =>
      tasks.worklog(wid).flatMap {
        case None => err(ErrorCode.WorklogNotFound)
        case Some(w) =>
          respond(access.project(s, w.projectId, Role.Edit)) { role =>
            if w.user.id != s.user.id && role < Role.Admin then err(ErrorCode.WorklogDeleteNotOwner)
            else
              tasks.deleteWorklog(wid) *> hub.emit(
                Op(s),
                w.projectId,
                Some(w.taskId),
                "worklog.deleted",
                Json.obj("worklogId" -> wid.asJson)
              ) *> NoContent()
          }
      }
    )

  private def getTaskComments(req: Request[IO], id: String): IO[Response[IO]] =
    withTask(req, id, Role.View)((_, t, _) => tasks.comments(t.id).flatMap(Ok(_)))

  private def postTaskComments(req: Request[IO], id: String): IO[Response[IO]] =
    withTask(req, id, Role.Edit)((s, t, role) =>
      body[CommentReq](req) { r =>
        // 日時・作成者の指定と、通知しない投稿（移行のため）は、プロジェクトの管理者（システム管理者を含む）だけ
        val overrides = r.createdAt.isDefined || r.author.isDefined || r.notifyUsers.contains(false)
        if !overrides then
          respond(svc.addComment(Op(s), t, r.body, r.internal.getOrElse(false)))(c =>
            tasks.deleteDraft(s.user.id, t.id) *> Created(c)
          )
        else if role < Role.Admin then fail(AppError(ErrorCode.CommentOverrideAdminOnly))
        else postCommentAs(s, t, r)
      }
    )

  /** 日時・作成者を指定したコメント（通知の有無も選べる. 監査ログに残す）. */
  private def postCommentAs(s: AuthSession, t: TaskCore, r: CommentReq): IO[Response[IO]] = {
    val zone = Op.zone(cfg.timezone)
    val at = r.createdAt.map(_.trim).filter(_.nonEmpty).map(ImportService.dateTime(_, zone))
    if at.exists(_.isEmpty) then fail(AppError(ErrorCode.CommentDateInvalid))
    else
      r.author.map(_.trim).filter(_.nonEmpty).traverse(access.commentAuthor(t.projectId, _)).flatMap {
        case Some(None) => fail(AppError(ErrorCode.CommentAuthorNotFound))
        case author =>
          val notify = r.notifyUsers.getOrElse(true)
          respond(svc.addComment(
            Op(s),
            t,
            r.body,
            r.internal.getOrElse(false),
            as = author.flatten,
            at = at.flatten,
            notify = notify
          ))(c =>
            activity.auditBy(
              s,
              "comment.as",
              t.id,
              io.circe.Json.obj(
                "commentId" -> io.circe.Json.fromString(c.id.toString),
                "author" -> author.flatten.fold(io.circe.Json.Null)(a => io.circe.Json.fromString(a.toString)),
                "createdAt" -> at.flatten.fold(io.circe.Json.Null)(x => io.circe.Json.fromString(x.toString)),
                "notify" -> io.circe.Json.fromBoolean(notify)
              )
            ) *> Created(c)
          )
      }
  }

  private def postCommentReactions(req: Request[IO], cid: UUID): IO[Response[IO]] =
    reaction(req, cid, on = true)

  private def deleteCommentReactions(req: Request[IO], cid: UUID): IO[Response[IO]] =
    reaction(req, cid, on = false)

  private def getTaskDraft(req: Request[IO], id: String): IO[Response[IO]] =
    withTask(req, id, Role.View)((s, t, _) => tasks.draft(s.user.id, t.id).flatMap(d => Ok(d.asJson)))

  private def putTaskDraft(req: Request[IO], id: String): IO[Response[IO]] =
    withTask(req, id, Role.Edit)((s, t, _) =>
      body[CommentReq](req)(r =>
        if !RichText.valid(r.body) then err(ErrorCode.DraftBodyInvalid)
        else if r.body.noSpaces.length > 1_000_000 then err(ErrorCode.DraftTooLarge)
        else if RichText.isBlank(r.body) then tasks.deleteDraft(s.user.id, t.id) *> NoContent()
        else tasks.saveDraft(s.user.id, t.id, r.body) *> NoContent()
      )
    )

  private def deleteTaskDraft(req: Request[IO], id: String): IO[Response[IO]] =
    withTask(req, id, Role.View)((s, t, _) => tasks.deleteDraft(s.user.id, t.id) *> NoContent())

  private def putComment(req: Request[IO], cid: UUID): IO[Response[IO]] =
    authed(req)(s =>
      tasks.commentAuthor(cid).flatMap {
        case None => err(ErrorCode.CommentNotFound)
        case Some((tid, _)) => respond(access.task(s, tid.toString, Role.Edit))((t, role) =>
            body[CommentReq](req)(r => respond(svc.updateComment(Op(s), t, cid, r.body, role))(Ok(_)))
          )
      }
    )

  /** コメントを、窓口の"ユーザ"に見せるかを切り替える. */
  private def putCommentInternal(req: Request[IO], cid: UUID): IO[Response[IO]] =
    authed(req)(s =>
      tasks.comment(cid).flatMap {
        case None => err(ErrorCode.CommentNotFound)
        case Some(c) => respond(access.task(s, c.taskId.toString, Role.Edit))((t, _) =>
            body[InternalReq](req)(r => respond(svc.setCommentInternal(Op(s), t, c, r.internal))(Ok(_)))
          )
      }
    )

  private def deleteComment(req: Request[IO], cid: UUID): IO[Response[IO]] =
    authed(req)(s =>
      tasks.commentAuthor(cid).flatMap {
        case None => err(ErrorCode.CommentNotFound)
        case Some((tid, _)) => respond(access.task(s, tid.toString, Role.Edit))((t, role) =>
            respond(svc.deleteComment(Op(s), t, cid, role))(_ => NoContent())
          )
      }
    )

  private def getTaskAttachments(req: Request[IO], id: String): IO[Response[IO]] =
    withTask(req, id, Role.View)((_, t, _) => tasks.attachments(t.id).flatMap(Ok(_)))

  private def postTaskAttachments(req: Request[IO], id: String): IO[Response[IO]] =
    withTask(req, id, Role.Edit)((s, t, _) =>
      if !files.available then err(ErrorCode.AttachmentStorageNotConfigured)
      else
        // internal=true: ヘルプデスクの内部メモに貼るもの（窓口の"ユーザ"には出さない. 公開のコメントに貼ると公開になる）
        withUpload(req, cfg.maxUploadBytes)(up =>
          files.save(Op(s), t, up, internal = param(req, "internal").contains("true")).flatMap(
            _.fold(err(ErrorCode.AttachmentStorageNotConfigured))(Created(_))
          )
        )
    )

  private def getAttachment(req: Request[IO], aid: UUID): IO[Response[IO]] =
    authed(req)(s =>
      tasks.attachment(aid).flatMap {
        case None => err(ErrorCode.AttachmentNotFound)
        case Some(a) =>
          respond(access.task(s, a.taskId.toString, Role.View))((_, _) =>
            files.download(a.key, a.fileName, a.contentType)
          )
      }
    )

  /** 添付を、窓口の"ユーザ"に見せるかを切り替える. */
  private def putAttachmentInternal(req: Request[IO], aid: UUID): IO[Response[IO]] =
    authed(req)(s =>
      tasks.attachment(aid).flatMap {
        case None => err(ErrorCode.AttachmentNotFound)
        case Some(a) =>
          respond(access.task(s, a.taskId.toString, Role.Edit))((t, _) =>
            body[InternalReq](req)(r =>
              (tasks.setAttachmentInternal(aid, r.internal) *>
                hub.touched(
                  Op(s),
                  t,
                  "attachments",
                  (if r.internal then "hidden" else "published") -> a.fileName.asJson
                )).whenA(a.internal != r.internal) *> NoContent()
            )
          )
      }
    )

  private def deleteAttachment(req: Request[IO], aid: UUID): IO[Response[IO]] =
    authed(req)(s =>
      tasks.attachment(aid).flatMap {
        case None => err(ErrorCode.AttachmentNotFound)
        case Some(a) =>
          respond(access.task(s, a.taskId.toString, Role.Edit))((t, _) =>
            tasks.deleteAttachment(aid).flatMap(k => files.remove(k.toList)) *>
              hub.touched(Op(s), t, "attachments", "removed" -> a.fileName.asJson) *> NoContent()
          )
      }
    )

  private def getTaskAutomations(req: Request[IO], id: String): IO[Response[IO]] =
    withTask(req, id, Role.View)((_, t, _) =>
      integ.rulesFor(t.projectId, "manual").flatMap(rs => Ok(rs.map(r => ManualRuleDto(r.id, r.name))))
    )

  private def postTaskAutomationRun(req: Request[IO], rid: UUID, id: String): IO[Response[IO]] =
    withTask(req, id, Role.Edit)((s, t, _) => respond(automation.manual(Op(s), rid, t))(_ => Accepted(Json.obj())))
}
