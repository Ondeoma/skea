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
import sbirds.observe.{Metrics, Telemetry}
import skea.shared.*

import java.util.UUID

/**
 * ヘルプデスク。
 *
 *  - 窓口（/api/help/…）: 問い合わせする"ユーザ"の API。自分に見えるタスク（自分が報告者か、自分・自分のグループに共有されたもの）だけを扱い、
 *    内部コメント・作業時間・ラベルなどエージェント向けのものは返さない。エージェントも同じ画面で確かめられる。
 *  - 設定（/api/projects/{id}/helpdesk・requester-groups）と、タスクの共有（/api/tasks/{id}/shares）: エージェントの API。
 */
final class HelpRoutes(help: HelpStore,
                       projects: ProjectStore,
                       tasks: TaskStore,
                       activity: ActivityStore,
                       svc: TaskService,
                       hub: EventHub,
                       notifier: NotifyService,
                       files: Attachments,
                       pending: PendingUploads,
                       reactions: CommentReactions,
                       val sessions: SessionAuth,
                       val access: ProjectAccess,
                       cfg: ApiConfig) extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    // ---------------------------------------------------------------- 窓口（"ユーザ"）
    case req @ GET -> Root / "api" / "help" / "projects" => getHelpProjects(req)
    case req @ GET -> Root / "api" / "help" / "portal" / key => getHelpPortal(req, key)
    case req @ POST -> Root / "api" / "help" / "portal" / key / "join" => postHelpPortalJoin(req, key)
    case req @ GET -> Root / "api" / "help" / "projects" / UuidVar(pid) / "tasks" => getHelpProjectTasks(req, pid)
    case req @ GET -> Root / "api" / "help" / "projects" / UuidVar(pid) / "search" => getHelpProjectSearch(req, pid)
    case req @ GET -> Root / "api" / "help" / "search" => getHelpSearch(req)
    case req @ GET -> Root / "api" / "help" / "projects" / UuidVar(pid) / "statuses" => getHelpProjectStatuses(req, pid)
    case req @ GET -> Root / "api" / "help" / "projects" / UuidVar(pid) / "form" => getHelpProjectForm(req, pid)
    case req @ GET -> Root / "api" / "help" / "projects" / UuidVar(pid) / "form-layout" =>
      getHelpProjectFormLayout(req, pid)
    case req @ POST -> Root / "api" / "help" / "projects" / UuidVar(pid) / "uploads" => postHelpProjectUploads(req, pid)
    case req @ GET -> Root / "api" / "help" / "uploads" / UuidVar(id) => getHelpUpload(req, id)
    case req @ GET -> Root / "api" / "help" / "projects" / UuidVar(pid) / "share-options" =>
      getHelpProjectShareOptions(req, pid)
    case req @ GET -> Root / "api" / "help" / "projects" / UuidVar(pid) / "share-user-options" =>
      getHelpProjectShareUserOptions(req, pid)
    case req @ GET -> Root / "api" / "help" / "projects" / UuidVar(pid) / "mention-options" =>
      getHelpProjectMentionOptions(req, pid)
    case req @ POST -> Root / "api" / "help" / "projects" / UuidVar(pid) / "tasks" => postHelpProjectTasks(req, pid)
    case req @ GET -> Root / "api" / "help" / "tasks" / id => getHelpTask(req, id)
    case req @ POST -> Root / "api" / "help" / "tasks" / id / "comments" => postHelpTaskComments(req, id)
    case req @ PUT -> Root / "api" / "help" / "tasks" / id / "comments" / UuidVar(cid) =>
      putHelpTaskComment(req, id, cid)
    case req @ DELETE -> Root / "api" / "help" / "tasks" / id / "comments" / UuidVar(cid) =>
      deleteHelpTaskComment(req, id, cid)
    case req @ POST -> Root / "api" / "help" / "tasks" / id / "comments" / UuidVar(cid) / "reactions" =>
      helpReaction(req, id, cid, on = true)
    case req @ DELETE -> Root / "api" / "help" / "tasks" / id / "comments" / UuidVar(cid) / "reactions" =>
      helpReaction(req, id, cid, on = false)
    case req @ GET -> Root / "api" / "help" / "tasks" / id / "mention-options" => getHelpTaskMentionOptions(req, id)
    case req @ POST -> Root / "api" / "help" / "tasks" / id / "attachments" => postHelpTaskAttachments(req, id)
    case req @ GET -> Root / "api" / "help" / "attachments" / UuidVar(aid) => getHelpAttachment(req, aid)
    case req @ GET -> Root / "api" / "help" / "tasks" / id / "shares" => getHelpTaskShares(req, id)
    case req @ PUT -> Root / "api" / "help" / "tasks" / id / "shares" => putHelpTaskShares(req, id)
    case req @ PATCH -> Root / "api" / "help" / "tasks" / id => patchHelpTask(req, id)
    case req @ DELETE -> Root / "api" / "help" / "tasks" / id => deleteHelpTask(req, id)
    case req @ POST -> Root / "api" / "help" / "tasks" / id / "close" => postHelpTaskClose(req, id)
    case req @ POST -> Root / "api" / "help" / "tasks" / id / "reopen" => postHelpTaskReopen(req, id)
    case req @ POST -> Root / "api" / "help" / "tasks" / id / "watch" => postHelpTaskWatch(req, id)
    case req @ DELETE -> Root / "api" / "help" / "tasks" / id / "watch" => deleteHelpTaskWatch(req, id)
    case req @ GET -> Root / "api" / "projects" / UuidVar(pid) / "helpdesk" => getProjectHelpdesk(req, pid)
    case req @ PUT -> Root / "api" / "projects" / UuidVar(pid) / "helpdesk" => putProjectHelpdesk(req, pid)
    case req @ POST -> Root / "api" / "projects" / UuidVar(pid) / "requester-groups" =>
      postProjectRequesterGroups(req, pid)
    case req @ PUT -> Root / "api" / "projects" / UuidVar(pid) / "requester-groups" / UuidVar(gid) =>
      putProjectRequesterGroup(req, pid, gid)
    case req @ DELETE -> Root / "api" / "projects" / UuidVar(pid) / "requester-groups" / UuidVar(gid) =>
      deleteProjectRequesterGroup(req, pid, gid)
    case req @ PUT -> Root / "api" / "projects" / UuidVar(pid) / "requester-groups" / UuidVar(gid) / "members" =>
      putProjectRequesterGroupMembers(req, pid, gid)
    case req @ DELETE ->
        Root / "api" / "projects" / UuidVar(pid) / "requester-groups" / UuidVar(gid) / "members" / UuidVar(uid) =>
      deleteProjectRequesterGroupMember(req, pid, gid, uid)
    case req @ GET -> Root / "api" / "tasks" / id / "shares" => getTaskShares(req, id)
    case req @ GET -> Root / "api" / "tasks" / id / "viewers" => getTaskViewers(req, id)
    case req @ PUT -> Root / "api" / "tasks" / id / "shares" => putTaskShares(req, id)
  }

  /** 参加している窓口の一覧。 */
  private def getHelpProjects(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s =>
      projects.memberships(s).flatMap(ms =>
        help.helpdeskProjects(ms.keys.toList).flatMap(ps => Ok(ps.map(p => portalDto(p, ms.get(p.id)))))
      )
    )

  private def getHelpPortal(req: Request[IO], key: String): IO[Response[IO]] =
    (help.projectByKey(key), sessions.fromRequest(req)).tupled.flatMap {
      case (Some(p), s) if p.helpdesk && !p.archived =>
        s.flatTraverse(x => projects.role(p.id, x)).flatMap {
          case Some(r) => Ok(portalDto(p, Some(r)))
          case None if p.acceptsGuests => Ok(portalDto(p, None))
          case None => err(ErrorCode.HelpPortalNotFound)
        }
      case _ => err(ErrorCode.HelpPortalNotFound)
    }

  private def postHelpPortalJoin(req: Request[IO], key: String): IO[Response[IO]] =
    sessionOnly(req)(s =>
      help.projectByKey(key).flatMap {
        case Some(p) if p.acceptsGuests =>
          projects.role(p.id, s).flatMap {
            case Some(r) => Ok(portalDto(p, Some(r)))
            case None if !p.domainAllowed(s.user.email) =>
              err(
                ErrorCode.HelpGuestDomainDenied,
                s"この窓口に登録できるのは ${p.guestDomains.map("@" + _).mkString("・")} のメールアドレスの人だけです"
              )
            case None =>
              Telemetry.span("helpdesk.signup", "project.id" -> p.id.toString) {
                help.join(p.id, s.user.id).flatTap(added =>
                  IO.whenA(added)(
                    activity.auditBy(s, "helpdesk.signup", p.id, Json.obj("key" -> p.key.asJson)) *>
                      Metrics.count("skea.helpdesk.signups", "project" -> p.key)
                  )
                )
              } *> Ok(portalDto(p, Some(Role.Requester)))
          }
        case _ => err(ErrorCode.HelpGuestNotAllowed)
      }
    )

  private def getHelpProjectTasks(req: Request[IO], pid: UUID): IO[Response[IO]] =
    withHelpProject(req, pid)((s, _, r) =>
      help.visibleTasks(pid, s.user.id, param(req, "done").contains("true"), agent = r.isAgent).flatMap(Ok(_))
    )

  private def getHelpProjectSearch(req: Request[IO], pid: UUID): IO[Response[IO]] =
    withHelpProject(req, pid)((s, _, r) =>
      SearchQuery.parse(param(req, "q").getOrElse("")) match {
        case Left(e) => Ok(HelpSearchResultDto(Nil, 0, Some(e)))
        case Right(q) =>
          Telemetry.span("helpdesk.search", "project.id" -> pid.toString) {
            help.search(
              pid,
              s.user.id,
              r.isAgent,
              q,
              Op(s).today,
              Op.zone(s.user.timezone).getId,
              intParam(req, "limit", 50, 200),
              param(req, "offset").flatMap(_.toIntOption).map(math.max(0, _)).getOrElse(0)
            )
          }.flatMap { res =>
            Metrics.count("skea.helpdesk.searches", "ok" -> res.isRight.toString) *>
              Ok(res.fold(e => HelpSearchResultDto(Nil, 0, Some(e)), identity))
          }
      }
    )

  /** 参加しているすべての窓口をまたいで探す（エージェントの窓口はすべて、"ユーザ"の窓口は自分に見えるものだけ）。 */
  private def getHelpSearch(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s =>
      SearchQuery.parse(param(req, "q").getOrElse("")) match {
        case Left(e) => Ok(HelpSearchResultDto(Nil, 0, Some(e)))
        case Right(q) =>
          projects.memberships(s).flatMap(ms =>
            help.helpdeskProjects(ms.keys.toList).flatMap { ps =>
              Telemetry.span("helpdesk.search", "scope" -> "all") {
                help.searchIn(
                  ps.map(p => p.id -> ms.get(p.id).exists(_.isAgent)),
                  s.user.id,
                  q,
                  Op(s).today,
                  Op.zone(s.user.timezone).getId,
                  intParam(req, "limit", 50, 200),
                  param(req, "offset").flatMap(_.toIntOption).map(math.max(0, _)).getOrElse(0)
                )
              }.flatMap(res =>
                Metrics.count("skea.helpdesk.searches", "ok" -> res.isRight.toString, "scope" -> "all") *>
                  Ok(res.fold(e => HelpSearchResultDto(Nil, 0, Some(e)), identity))
              )
            }
          )
      }
    )

  private def getHelpProjectStatuses(req: Request[IO], pid: UUID): IO[Response[IO]] =
    withHelpProject(req, pid)((_, _, _) => projects.statuses(pid).flatMap(Ok(_)))

  private def getHelpProjectForm(req: Request[IO], pid: UUID): IO[Response[IO]] =
    withHelpProject(req, pid)((_, _, _) => formFields(pid).flatMap(Ok(_)))

  /** 新しい問い合わせの項目の並び（title・description、設定で出す priority・due と field:<ID>. 窓口のフォームに出す項目だけ）. */
  private def getHelpProjectFormLayout(req: Request[IO], pid: UUID): IO[Response[IO]] =
    withHelpProject(req, pid)((_, _, _) =>
      (projects.layout(pid), formFields(pid)).mapN((l, fs) => FormLayout.help(l.help, fs, l.helpExtras)).flatMap(Ok(_))
    )

  private def postHelpProjectUploads(req: Request[IO], pid: UUID): IO[Response[IO]] =
    withHelpProject(req, pid)((s, _, _) =>
      if !files.available then err(ErrorCode.AttachmentStorageNotConfigured)
      else
        withUpload(req, cfg.maxUploadBytes)(up =>
          respond(pending.put(s.user.id, pid, up, "/api/help/uploads"))(a =>
            Metrics.count("skea.helpdesk.uploads") *> Created(a)
          )
        )
    )

  private def getHelpUpload(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req)(s => pending.download(s.user.id, id))

  private def portalDto(p: HelpdeskProject, role: Option[Role]) =
    HelpPortalDto(p.id, p.key, p.name, p.description, p.acceptsGuests, role.map(_.asString))

  /** 窓口で見せる添付ファイルの URL（エージェントの /api/attachments は"ユーザ"には使えない）。 */
  private def helpUrl(a: AttachmentDto): AttachmentDto = a.copy(url = s"/api/help/attachments/${a.id}")

  /** 本文に埋め込んだ画像・ファイルのリンクも窓口の URL にする（そのタスクの添付だけが読める）。 */
  private def helpHtml(html: String): String = html.replace("\"/api/attachments/", "\"/api/help/attachments/")

  /** helpHtml の逆: 窓口の画面で編集した本文の画像・ファイルの URL を、保存する形（タスクの添付の URL）に戻す。 */
  private def taskUrls(doc: Json): Json =
    io.circe.parser.parse(doc.noSpaces.replace("\"/api/help/attachments/", "\"/api/attachments/")).getOrElse(doc)

  /** ヘルプデスクのプロジェクトに参加していれば（"ユーザ"でもエージェントでも）処理する。 */
  private def withHelpProject(
    req: Request[IO],
    pid: UUID)(f: (AuthSession, HelpdeskProject, Role) => IO[Response[IO]]): IO[Response[IO]] =
    authed(req)(s =>
      help.project(pid).flatMap {
        case Some(p) if p.helpdesk && !p.archived => respond(access.project(s, pid, Role.Requester))(r => f(s, p, r))
        case _ => err(ErrorCode.HelpPortalNotFound)
      }
    )

  /** 窓口でタスクを扱えるか: エージェントはすべて、"ユーザ"は自分に見えるものだけ（見えなければ 404）。 */
  private def helpTask(s: AuthSession, id: String): Res[(TaskCore, Role)] =
    access.task(s, id, Role.Requester).flatMap {
      case Left(f) => IO.pure(Left(f))
      case Right((t, r)) =>
        help.project(t.projectId).flatMap {
          case Some(p) if p.helpdesk && !p.archived =>
            (if r.isAgent then IO.pure(true) else help.canSee(t.id, s.user.id))
              .map(ok => Either.cond(ok, (t, r), AppError(ErrorCode.TaskNotFound)))
          case _ => IO.pure(Left(AppError(ErrorCode.TaskNotFound)))
        }
    }

  private def withHelpTask(req: Request[IO],
                           id: String)(f: (AuthSession, TaskCore, Role) => IO[Response[IO]]): IO[Response[IO]] =
    authed(req)(s =>
      respond(helpTask(s, id))((t, r) => f(s, t, r))
    )

  /** 書き込むとき: "ユーザ"か、編集できるエージェント（閲覧だけのエージェントは、ふつうの画面と同じく書けない）。 */
  private def withHelpWrite(req: Request[IO],
                            id: String)(f: (AuthSession, TaskCore, Role) => IO[Response[IO]]): IO[Response[IO]] =
    withHelpTask(req, id)((s, t, r) =>
      if r.isAgent && r < Role.Edit then err(ErrorCode.ProjectEditRequired) else f(s, t, r)
    )

  private def detail(s: AuthSession, t: TaskCore, r: Role): IO[Response[IO]] =
    (
      help.task(t.id, s.user.id),
      help.project(t.projectId),
      tasks.comments(t.id, withInternal = false),
      tasks.attachments(t.id).map(_.filterNot(_.internal)),
      help.shareNames(t.id),
      tasks.watchers(t.id),
      help.formValues(t.id),
      projects.commentRules(t.projectId)
    ).tupled.flatMap {
      case (Some(ht), Some(p), cs, as, names, ws, fs, rules) =>
        activity.markTaskRead(s.user.id, t.id).whenA(s.isSession) *>
          agentWatchers(p, ws).flatMap(agents =>
            Ok(HelpTaskDetailDto(
              ht,
              p.key,
              p.name,
              t.description,
              helpHtml(t.description.fold("")(RichText.toHtml)),
              cs.map(c => c.copy(html = helpHtml(c.html))),
              as.map(helpUrl),
              names,
              ws.contains(s.user.id),
              r.isAgent,
              fs,
              canClose(s, t, r, p),
              canEdit(s, t, r, p),
              canDelete(s, t, r, p),
              rules.canEdit(r),
              rules.canDelete(r),
              agents
            ))
          )
      case _ => err(ErrorCode.TaskNotFound)
    }

  /** ウォッチしている人（ids）のうちのエージェント. 設定で見せないなら None。"ユーザ"は名前を出さない。 */
  private def agentWatchers(p: HelpdeskProject, ids: List[UUID]): IO[Option[List[UserBrief]]] =
    if p.showWatchers then projects.audience(p.id).map(as => Some(as.filter(a => ids.contains(a.id))))
    else IO.pure(None)

  /** 新しい問い合わせを、プロジェクトの編集者・管理者（回答するエージェント）に知らせる。 */
  private def notifyAgents(op: Op, t: TaskDto): IO[Unit] =
    projects.usersWithRole(t.projectId, "edit").flatMap(ids =>
      notifier.send(
        NotificationKind.Request,
        ids.toSet,
        Some(op.userId),
        t.projectId,
        Some(t.id),
        None,
        s"${t.key} 新しい問い合わせ",
        t.title,
        s"/tasks/${t.key}",
        mail = NotifyMail.Extra(Some(t.key), Some(t.title))
      )
    )

  /**
   * 窓口での共有先: 今の共有（自分が共有したものは外せる）と、共有できるグループと人（shareables を参照）。
   * 共有できるのは、自分が問い合わせたタスクだけ。
   */
  private def helpShares(s: AuthSession, t: TaskCore): IO[HelpSharesDto] = {
    val mine = t.reporterId.contains(s.user.id)
    (shareables(s, t.projectId), help.groupShares(t.id), help.userShares(t.id)).tupled.map {
      case ((gs, groups, mates), cur, curU) => {
        val (allowed, allowedU) = if mine then (groups, mates) else (Nil, Nil)
        val curIds = cur.map(_._1).toSet
        val curUIds = curU.map(_._1.id).toSet
        HelpSharesDto(
          cur.flatMap((gid, by) =>
            gs.find(_.id == gid).map(g =>
              HelpShareItemDto(gid, RequesterGroups.path(gs, g), mine && by.contains(s.user.id))
            )
          ),
          allowed.filterNot(g => curIds(g.id)).map(g =>
            HelpShareItemDto(g.id, RequesterGroups.path(gs, g), removable = true)
          )
            .sortBy(_.name),
          mine && (allowed.nonEmpty || allowedU.nonEmpty),
          curU.map((u, by) => HelpShareUserDto(u.id, u.name, mine && by.contains(s.user.id))),
          allowedU.filterNot(u => curUIds(u.id)).map(u => HelpShareUserDto(u.id, u.name, removable = true))
        )
      }
    }
  }

  /**
   * "ユーザ"が共有できるもの: グループ（自分のメールアドレスと同じドメインのもの、自分が入っているもの、所属しないユーザにも公開しているもの）と、
   * 人（自分が入っているグループのほかのメンバーで、このプロジェクトの"ユーザ"）。プロジェクトの全グループも返す。
   */
  private def shareables(s: AuthSession,
                         projectId: UUID): IO[(List[RequesterGroupDto], List[RequesterGroupDto], List[UserBrief])] =
    (help.groups(projectId), projects.members(projectId)).mapN { (gs, ms) =>
      val mine = gs.filter(_.members.exists(_.id == s.user.id))
      val requesters = ms.filter(_.role == Roles.Requester).map(_.user.id).toSet
      (
        gs,
        (RequesterGroups.shareable(gs, s.user.email) ++ mine).distinctBy(_.id),
        mine.flatMap(_.members).distinctBy(_.id).filter(u => u.id != s.user.id && requesters(u.id)).sortBy(_.name)
      )
    }

  /** このメールアドレスの"ユーザ"が共有できるグループ（id と階層の名前）。 */
  private def shareOptions(s: AuthSession, projectId: UUID): IO[List[HelpShareItemDto]] =
    shareables(s, projectId).map((gs, groups, _) =>
      groups.map(g => HelpShareItemDto(g.id, RequesterGroups.path(gs, g), removable = true)).sortBy(_.name)
    )

  /** 個人で共有できる人（自分が入っているグループのほかのメンバー）。 */
  private def shareUserOptions(s: AuthSession, projectId: UUID): IO[List[HelpShareUserDto]] =
    shareables(s, projectId).map(_._3.map(u => HelpShareUserDto(u.id, u.name, removable = true)))

  /** 窓口のフォームに出す項目（カスタムフィールドのうち helpForm のもの）。 */
  private def formFields(projectId: UUID): IO[List[CustomFieldDto]] =
    projects.fields(projectId).map(_.filter(_.helpForm))

  /** フォームの入力を確かめる（フォームにない項目は受け付けず、必須の項目は空にできない）。値の形はタスクの作成で確かめる。 */
  private def formInput(form: List[CustomFieldDto], values: Map[String, Json]): Either[AppError, Map[String, Json]] = {
    def blank(j: Json) = j.isNull || j.asString.exists(_.trim.isEmpty) || j.asArray.exists(_.isEmpty)
    values.keys.find(k => !form.exists(_.id.toString == k)) match {
      case Some(_) => Left(AppError(ErrorCode.HelpFormFieldUnknown))
      case None =>
        form.find(f => f.required && values.get(f.id.toString).forall(blank)) match {
          case Some(f) => Left(AppError(ErrorCode.HelpFormFieldRequired, s"「${f.name}」を入力してください"))
          case None => Right(values.filterNot((_, v) => blank(v)))
        }
    }
  }

  private val notSameDomain = AppError(ErrorCode.HelpShareDomainMismatch)

  /**
   * "ユーザ"が自分の問い合わせの共有先を want（自分が共有したいグループの全体）と wantU（個人の全体. None なら変えない）にする。
   * ほかの人（エージェント）が共有したものはそのまま残し、外せるのは自分が共有したものだけ。共有した人はウォッチャーにも登録し、通知する。
   */
  private def requesterShare(s: AuthSession, t: TaskCore, want0: List[UUID], wantU0: Option[List[UUID]]): Res[Unit] =
    if !t.reporterId.contains(s.user.id) then IO.pure(Left(AppError(ErrorCode.HelpShareNotOwner)))
    else
      (shareables(s, t.projectId), help.groupShares(t.id), help.userShares(t.id)).tupled.flatMap {
        case ((_, groups, mates), cur, curU) => {
          def merge(cur: List[(UUID, Option[UUID])], want: List[UUID]) = {
            val kept = cur.filter((id, by) => !by.contains(s.user.id) || want.contains(id)).map(_._1)
            (kept, want.filterNot(kept.contains))
          }
          val (kept, adding) = merge(cur, want0.distinct)
          val curUIds = curU.map((u, by) => (u.id, by))
          val (keptU, addingU) = wantU0.fold((curUIds.map(_._1), Nil))(w => merge(curUIds, w.distinct))
          if adding.exists(g => !groups.exists(_.id == g)) then IO.pure(Left(notSameDomain))
          else if addingU.exists(u => !mates.exists(_.id == u)) then
            IO.pure(Left(AppError(ErrorCode.HelpShareUserNotMate)))
          else {
            val op = Op(s)
            Telemetry.span("helpdesk.share", "task.id" -> t.id.toString, "by" -> "requester")(
              help.setShares(t.id, t.projectId, (kept ++ adding).distinct, (keptU ++ addingU).distinct, s.user.id)
            ).flatMap {
              case Left(f) => IO.pure(Left(f))
              case Right(added) =>
                (hub.touched(op, t, "shares") *> Metrics.count("skea.helpdesk.shares", "by" -> "requester") *>
                  notifier.send(
                    NotificationKind.Shared,
                    added,
                    Some(op.userId),
                    t.projectId,
                    Some(t.id),
                    None,
                    s"${t.key} が共有されました",
                    t.title,
                    s"/tasks/${t.key}",
                    mail = NotifyMail.Extra(Some(t.key), Some(t.title))
                  )).as(Right(()))
            }
          }
        }
      }

  private def getHelpProjectShareOptions(req: Request[IO], pid: UUID): IO[Response[IO]] =
    withHelpProject(req, pid)((s, _, _) => shareOptions(s, pid).flatMap(Ok(_)))

  private def getHelpProjectShareUserOptions(req: Request[IO], pid: UUID): IO[Response[IO]] =
    withHelpProject(req, pid)((s, _, _) => shareUserOptions(s, pid).flatMap(Ok(_)))

  private def postHelpProjectTasks(req: Request[IO], pid: UUID): IO[Response[IO]] =
    withHelpProject(req, pid)((caller, _, role) =>
      body[HelpRequestReq](req)(r =>
        r.onBehalfOf.fold(r.onBehalfOfEmail.filter(_.trim.nonEmpty).traverse(e =>
          sessions.userIdByEmail(e).map(_.toRight(AppError(ErrorCode.HelpOnBehalfNotMember)))
        ).map(_.sequence))(id => IO.pure(Right(Some(id)))).flatMap {
          case Left(f) => IO.pure(Left(f))
          case Right(by) => reporter(caller, role, pid, by)
        }.flatMap {
          case Left(f) => fail(f)
          case Right(s) => createRequest(s, caller, role, pid, r)
        }
      )
    )

  /**
   * 起票する人: ふつうは本人。onBehalfOf は、窓口のエージェントであるエージェント専用アカウント（skakapo など）だけが、
   * 窓口のメンバーを依頼者に指定できる（代理の起票）。
   */
  private def reporter(s: AuthSession, role: Role, pid: UUID, onBehalfOf: Option[UUID]): Res[AuthSession] =
    onBehalfOf.filterNot(_ == s.user.id) match {
      case None => IO.pure(Right(s))
      case Some(_) if !AgentAccounts.isAgent(s.user.sub) || !role.isAgent =>
        IO.pure(Left(AppError(ErrorCode.HelpOnBehalfNotAllowed)))
      case Some(uid) => sessions.onBehalfOf(s, uid).flatMap {
          case None => IO.pure(Left(AppError(ErrorCode.HelpOnBehalfNotMember)))
          case Some(rs) =>
            access.project(rs, pid, Role.Requester).map(_.left.map(_ => AppError(ErrorCode.HelpOnBehalfNotMember)).map(
              _ => rs
            ))
        }
    }

  /**
   * 問い合わせを作る（s は起票する人。代理の起票なら、caller が代理で起票したことを社内メモに残す）。"ユーザ"が作るときは、説明のメンションを共有を付けた後に出す（見られる人と、許されたエージェントにだけ.
   * 共有する前は共有先の人も見られないため）。
   */
  private def createRequest(s: AuthSession,
                            caller: AuthSession,
                            role: Role,
                            pid: UUID,
                            r: HelpRequestReq): IO[Response[IO]] = {
    val op = Op(s)
    val requester = !role.isAgent
    val groups = r.groupIds.getOrElse(Nil).distinct
    val users = r.userIds.getOrElse(Nil).distinct
    // 共有先とフォームの入力を先に確かめる（だめなら作らない）
    (shareables(s, pid), formFields(pid), projects.layout(pid)).tupled.flatMap {
      case ((_, os, mates), form, layout) =>
        // 優先度・期日は、窓口のフォームに出しているときだけ受け取る（出していなければ無視する）
        def extra(k: String, v: Option[String]) =
          v.map(_.trim).filter(_.nonEmpty).filter(_ => layout.helpExtras.contains(k))
        (if !groups.forall(g => os.exists(_.id == g)) then Left(notSameDomain)
         else if !users.forall(u => mates.exists(_.id == u)) then Left(AppError(ErrorCode.HelpShareUserNotMate))
         else formInput(form, r.fields.getOrElse(Map.empty))) match {
          case Left(f) => fail(f)
          case Right(values) =>
            Telemetry.span("helpdesk.request.create", "project.id" -> pid.toString) {
              // 説明は Tiptap の文書か、文字列（Markdown）。貼った画像（一時置き場）は添付の URL にする
              val desc0 = r.description.map(d => d.asString.fold(d)(RichText.fromMarkdown))
              (
                pending.adopt(desc0, s.user.id, pid),
                leadAssignee(pid),
                activeSprint(pid)
              ).tupled.flatMap {
                case ((desc, pend), lead, sprint) =>
                  svc.create(
                    op,
                    pid,
                    CreateTaskReq(
                      r.title.trim.take(300),
                      desc,
                      assigneeId = lead,
                      sprintId = sprint,
                      fields = values,
                      priority = extra("priority", r.priority),
                      dueDate = extra("due", r.dueDate)
                    ),
                    need = Role.Requester,
                    inquiry = true,
                    mentionDescription = !requester
                  )
                    .flatTap(_.traverse_(t => pending.attach(pend, s.user.id, t.id)))
              }
            }.flatMap {
              case Left(f) => fail(f)
              case Right(t) =>
                val share = if groups.isEmpty && users.isEmpty then IO.pure(Right(()))
                else
                  tasks.core(t.id).flatMap(_.fold(IO.pure(Right(()): Either[AppError, Unit]))(c =>
                    requesterShare(s, c, groups, Some(users))
                  ))
                val behalf = IO.whenA(caller.user.id != s.user.id)(
                  tasks.core(t.id).flatMap(_.traverse_(c =>
                    svc.addComment(
                      Op(caller),
                      c,
                      s"${caller.user.name} が ${s.user.name} さんの代理で起票しました。".asJson,
                      internal = true
                    )
                  ))
                )
                // "ユーザ"が書いた説明のメンション（共有を付けた後に、見られる人と許されたエージェントへ）
                val mentions = IO.whenA(requester)(
                  tasks.core(t.id).flatMap(_.traverse_(c =>
                    c.description.traverse_(d =>
                      mentionOptions(s, c, role).flatMap(o => svc.mentionInDescription(op, c, d, o.map(_.id).toSet))
                    )
                  ))
                )
                share *> behalf *> mentions *> notifyAgents(op, t) *> Metrics.count(
                  "skea.helpdesk.requests.created",
                  "via" -> op.via,
                  "shared" -> (groups.nonEmpty || users.nonEmpty).toString,
                  "on_behalf" -> (caller.user.id != s.user.id).toString
                ) *>
                  help.task(t.id, s.user.id).flatMap(_.fold(err(ErrorCode.TaskNotFound))(Created(_)))
            }
        }
    }
  }

  /**
   * 新しい問い合わせを入れるスプリント（アクティブスプリント. なければバックログ）. スプリントを自動で管理するヘルプデスクでは、
   * DB のトリガーがアクティブスプリントに置き直す. ふつうのスプリント管理なら、エージェントがあとでバックログなどへ移せる.
   */
  private def activeSprint(pid: UUID): IO[Option[UUID]] =
    projects.sprints(pid, includeClosed = false).map(_.find(_.state == "active").map(_.id))

  /** 窓口の問い合わせの担当者（問い合わせる側は選べない）: プロジェクトのリーダー. 担当者にできない人（無効・プロジェクトを外れた）なら空. */
  private def leadAssignee(pid: UUID): IO[Option[UUID]] =
    (projects.find(pid), projects.audience(pid)).mapN((p, a) =>
      p.flatMap(_.leadId).filter(id => a.exists(_.id == id))
    )

  private def getHelpTask(req: Request[IO], id: String): IO[Response[IO]] =
    withHelpTask(req, id)(detail)

  /**
   * 窓口のコメントでメンションできる人: そのタスクを見られる人（自分を除く）と、エージェント（エージェント本人か、
   * プロジェクトの設定 mentionAgents で許されているとき）。同じ人はエージェントとして出す。
   * q は名前・メールアドレスの絞り込み（メールアドレスは返さない）。
   */
  private def mentionOptions(s: AuthSession,
                             t: TaskCore,
                             r: Role,
                             q: Option[String] = None): IO[List[MentionOptionDto]] =
    (help.viewers(t.id, q), help.project(t.projectId)).tupled.flatMap { (vs, p) =>
      val agents =
        if r.isAgent || p.exists(_.mentionAgents) then projects.audience(t.projectId, q)
        else IO.pure(Nil)
      agents.map(mentionList(s, vs, _))
    }

  /** メンションの候補の並び（"ユーザ"・エージェントの順. 両方に居る人はエージェントとして出し、自分は除く）。 */
  private def mentionList(s: AuthSession, users: List[UserBrief], agents: List[UserBrief]): List[MentionOptionDto] = {
    val agentIds = agents.map(_.id).toSet
    (users.filterNot(u => agentIds(u.id)).map(u => MentionOptionDto(u.id, u.name, u.avatarUrl, agent = false)) ++
      agents.map(u => MentionOptionDto(u.id, u.name, u.avatarUrl, agent = true))).filterNot(_.id == s.user.id)
  }

  /**
   * 問い合わせを作るときにメンションできる人: 共有先に選べる人（同じグループの人. 共有すると届く）と、エージェント
   * （エージェント本人か、設定 mentionAgents で許されているとき）。
   */
  private def getHelpProjectMentionOptions(req: Request[IO], pid: UUID): IO[Response[IO]] =
    withHelpProject(req, pid)((s, p, role) => {
      val q = param(req, "q")
      shareables(s, pid).flatMap { case (_, _, mates) =>
        (
          help.usersIn(mates.map(_.id).toSet, q),
          if role.isAgent || p.mentionAgents then projects.audience(pid, q) else IO.pure(Nil)
        ).flatMapN((us, as) => Ok(mentionList(s, us, as)))
      }
    })

  private def getHelpTaskMentionOptions(req: Request[IO], id: String): IO[Response[IO]] =
    withHelpTask(req, id)((s, t, r) => mentionOptions(s, t, r, param(req, "q")).flatMap(Ok(_)))

  /** 窓口のコメントで、メンションを通知してよい人（"ユーザ"は mentionOptions の人だけ. エージェントは決めない）。 */
  private def mentionable(s: AuthSession, t: TaskCore, r: Role): IO[Option[Set[UUID]]] =
    if r.isAgent then IO.pure(None) else mentionOptions(s, t, r).map(o => Some(o.map(_.id).toSet))

  /** 窓口からのコメント。"ユーザ"のメンションは、mentionOptions の人だけに通知する。 */
  private def postHelpTaskComments(req: Request[IO], id: String): IO[Response[IO]] =
    withHelpWrite(req, id)((s, t, r) =>
      body[CommentReq](req)(c =>
        mentionable(s, t, r).flatMap(ok =>
          respond(svc.addComment(Op(s), t, c.body, internal = false, groupMentions = r.isAgent, mentionable = ok))(
            dto =>
              Metrics.count("skea.helpdesk.replies", "from" -> (if r.isAgent then "agent" else "requester")) *>
                Created(dto.copy(html = helpHtml(dto.html)))
          )
        )
      )
    )

  /** 窓口で見えるコメント（このタスクの、内部メモでないもの）だけを扱う。 */
  private def withHelpComment(req: Request[IO], id: String, cid: UUID)(
    f: (AuthSession, TaskCore, Role) => IO[Response[IO]]): IO[Response[IO]] =
    withHelpWrite(req, id)((s, t, r) =>
      tasks.comment(cid).flatMap {
        case Some(c) if c.taskId == t.id && !c.internal => f(s, t, r)
        case _ => err(ErrorCode.CommentNotFound)
      }
    )

  /** 自分のコメントを編集する（できるかは、エージェントと"ユーザ"で別の設定. TaskService が確かめる）。 */
  private def putHelpTaskComment(req: Request[IO], id: String, cid: UUID): IO[Response[IO]] =
    withHelpComment(req, id, cid)((s, t, r) =>
      body[CommentReq](req)(c =>
        mentionable(s, t, r).flatMap(ok =>
          respond(svc.updateComment(Op(s), t, cid, taskUrls(c.body), r, groupMentions = r.isAgent, mentionable = ok))(
            dto => Ok(dto.copy(html = helpHtml(dto.html)))
          )
        )
      )
    )

  private def deleteHelpTaskComment(req: Request[IO], id: String, cid: UUID): IO[Response[IO]] =
    withHelpComment(req, id, cid)((s, t, r) => respond(svc.deleteComment(Op(s), t, cid, r))(_ => NoContent()))

  /** 窓口で見えるコメントなら、"ユーザ"もエージェントもリアクションを付けられる。 */
  private def helpReaction(req: Request[IO], id: String, cid: UUID, on: Boolean): IO[Response[IO]] =
    withHelpComment(req, id, cid)((s, t, _) =>
      reactionEmoji(req, on).flatMap(e => respond(reactions.react(s, t, cid, e, on))(Ok(_)))
    )

  private def postHelpTaskAttachments(req: Request[IO], id: String): IO[Response[IO]] =
    withHelpWrite(req, id)((s, t, _) =>
      if !files.available then err(ErrorCode.AttachmentStorageNotConfigured)
      else
        withUpload(req, cfg.maxUploadBytes)(up =>
          files.save(Op(s), t, up).flatMap(_.fold(err(ErrorCode.AttachmentStorageNotConfigured))(a =>
            Created(helpUrl(a))
          ))
        )
    )

  private def getHelpAttachment(req: Request[IO], aid: UUID): IO[Response[IO]] =
    authed(req)(s =>
      tasks.attachment(aid).flatMap {
        case None => err(ErrorCode.AttachmentNotFound)
        case Some(a) =>
          respond(helpTask(s, a.taskId.toString)) {
            // 内部メモに貼った添付は"ユーザ"には無いものとする
            case (_, r) if a.internal && !r.isAgent => err(ErrorCode.AttachmentNotFound)
            case _ => files.download(a.key, a.fileName, a.contentType)
          }
      }
    )

  private def getHelpTaskShares(req: Request[IO], id: String): IO[Response[IO]] =
    withHelpTask(req, id)((s, t, _) => helpShares(s, t).flatMap(Ok(_)))

  private def putHelpTaskShares(req: Request[IO], id: String): IO[Response[IO]] =
    withHelpTask(req, id)((s, t, _) =>
      body[HelpSharesReq](req)(r =>
        respond(requesterShare(s, t, r.groupIds, r.userIds))(_ => helpShares(s, t).flatMap(Ok(_)))
      )
    )

  /** 窓口で完了・再開できるか: 起票した"ユーザ"本人で、プロジェクトの設定（requesterClose）で許しているとき。 */
  private def canClose(s: AuthSession, t: TaskCore, r: Role, p: HelpdeskProject): Boolean =
    !r.isAgent && p.requesterClose && t.reporterId.contains(s.user.id)

  /** 窓口で件名・本文を編集できるか: 起票した"ユーザ"本人で、プロジェクトの設定（requesterEdit. 既定はできない）で許しているとき。 */
  private def canEdit(s: AuthSession, t: TaskCore, r: Role, p: HelpdeskProject): Boolean =
    !r.isAgent && p.requesterEdit && t.reporterId.contains(s.user.id)

  /**
   * 起票した本人が件名・本文を変える（送った項目だけ。ほかの項目は見ない）。履歴・Webhook・自動化はエージェントの変更と同じ。
   * 窓口の画面の画像の URL（/api/help/attachments/…）は、タスクの添付の URL に戻して保存する（表示のときに窓口の URL にする）。
   */
  private def patchHelpTask(req: Request[IO], id: String): IO[Response[IO]] =
    withHelpTask(req, id)((s, t, r) =>
      body[Json](req)(b =>
        help.project(t.projectId).flatMap {
          case Some(p) if canEdit(s, t, r, p) =>
            val title = b.hcursor.downField("title").focus.map("title" -> _)
            val desc = b.hcursor.downField("description").focus.map(d => "description" -> taskUrls(d))
            respond(IO.pure(svc.parsePatch(Json.fromFields(title.toList ++ desc))).flatMap {
              case Left(e) => IO.pure(Left(e))
              case Right(ch) => mentionable(s, t, r).flatMap(ok => svc.update(Op(s), t, ch, ok))
            })(_ => Metrics.count("skea.helpdesk.requester_edit") *> NoContent())
          case _ => err(ErrorCode.HelpEditNotAllowed)
        }
      )
    )

  /** 窓口で削除できるか: 起票した"ユーザ"本人で、プロジェクトの設定（requesterDelete. 既定はできない）で許しているとき。 */
  private def canDelete(s: AuthSession, t: TaskCore, r: Role, p: HelpdeskProject): Boolean =
    !r.isAgent && p.requesterDelete && t.reporterId.contains(s.user.id)

  /** 起票した本人が問い合わせを削除する（サブタスク・添付・コメントもあわせて. Webhook・自動化はエージェントの削除と同じ）。 */
  private def deleteHelpTask(req: Request[IO], id: String): IO[Response[IO]] =
    withHelpTask(req, id)((s, t, r) =>
      help.project(t.projectId).flatMap {
        case Some(p) if canDelete(s, t, r, p) =>
          respond(svc.delete(Op(s), t))(_ => Metrics.count("skea.helpdesk.requester_delete") *> NoContent())
        case _ => err(ErrorCode.HelpDeleteNotAllowed)
      }
    )

  /** 完了にする（そのプロジェクトの、完了の区分の最初のステータス）。 */
  private def postHelpTaskClose(req: Request[IO], id: String): IO[Response[IO]] =
    setHelpCategory(req, id, List(StatusCategory.Done), "close")

  /** 再開する（作業前の区分の最初のステータス. なければ進行中）。 */
  private def postHelpTaskReopen(req: Request[IO], id: String): IO[Response[IO]] =
    setHelpCategory(req, id, List(StatusCategory.Todo, StatusCategory.InProgress), "reopen")

  /** 起票した本人が、ステータスを区分 cats の（先にあるものを優先して）最初のステータスにする。履歴・通知・自動化はエージェントの変更と同じ。 */
  private def setHelpCategory(req: Request[IO], id: String, cats: List[String], action: String): IO[Response[IO]] =
    withHelpTask(req, id)((s, t, r) =>
      help.project(t.projectId).flatMap {
        case Some(p) if canClose(s, t, r, p) =>
          projects.statuses(t.projectId).flatMap(sts =>
            cats.flatMap(c => sts.find(_.category == c)).headOption match {
              case None => err(ErrorCode.HelpCloseNoStatus)
              case Some(st) if st.id == t.statusId => NoContent()
              case Some(st) =>
                respond(svc.move(Op(s), t, MoveTaskReq(Some(st.id), None, None, None, None)))(_ =>
                  Metrics.count("skea.helpdesk.requester_status", "action" -> action) *> NoContent()
                )
            }
          )
        case _ => err(ErrorCode.HelpCloseNotAllowed)
      }
    )

  private def postHelpTaskWatch(req: Request[IO], id: String): IO[Response[IO]] =
    withHelpTask(req, id)((s, t, _) => tasks.watch(t.id, s.user.id) *> NoContent())

  private def deleteHelpTaskWatch(req: Request[IO], id: String): IO[Response[IO]] =
    withHelpTask(req, id)((s, t, _) => tasks.unwatch(t.id, s.user.id) *> NoContent())

  private def getProjectHelpdesk(req: Request[IO], pid: UUID): IO[Response[IO]] =
    withProject(req, pid, Role.View)((_, _) =>
      help.settings(pid).flatMap(_.fold(err(ErrorCode.HelpdeskSettingsNotFound))(Ok(_)))
    )

  private def putProjectHelpdesk(req: Request[IO], pid: UUID): IO[Response[IO]] =
    withProject(req, pid, Role.Admin)((s, _) =>
      body[HelpdeskSettingsReq](req)(r =>
        if r.guestDomains.exists(d => !d.trim.stripPrefix("@").matches("^[A-Za-z0-9.-]*$")) then
          err(ErrorCode.HelpDomainInvalid)
        else if r.doneHideDays.exists(d => d < 0 || d > 3650) then
          err(ErrorCode.HelpBoardDaysInvalid)
        // 画面はこの知らせでプロジェクトの設定（スプリント）を読み直す
        else
          help.updateSettings(pid, r) *> activity.auditBy(s, "project.helpdesk", pid, r.asJson) *>
            hub.emit(Op(s), pid, None, "project.helpdesk", Json.obj("helpdesk" -> r.helpdesk.asJson)) *> NoContent()
      )
    )

  private def postProjectRequesterGroups(req: Request[IO], pid: UUID): IO[Response[IO]] =
    withProject(req, pid, Role.Admin)((s, _) =>
      body[RequesterGroupReq](req)(r =>
        if r.name.trim.isEmpty || r.name.length > 100 then err(ErrorCode.HelpGroupNameTooLong)
        else
          help.createGroup(pid, r).flatMap(_.fold(
            fail,
            id =>
              activity.auditBy(s, "helpdesk.group.create", pid, Json.obj("name" -> r.name.asJson)) *>
                Created(Json.obj("id" -> id.asJson))
          ))
      )
    )

  private def putProjectRequesterGroup(req: Request[IO], pid: UUID, gid: UUID): IO[Response[IO]] =
    withProject(req, pid, Role.Admin)((s, _) =>
      body[RequesterGroupReq](req)(r =>
        if r.name.trim.isEmpty || r.name.length > 100 then err(ErrorCode.HelpGroupNameTooLong)
        else
          help.updateGroup(
            pid,
            gid,
            r
          ).flatMap(_.fold(fail, _ => activity.auditBy(s, "helpdesk.group.update", pid) *> NoContent()))
      )
    )

  private def deleteProjectRequesterGroup(req: Request[IO], pid: UUID, gid: UUID): IO[Response[IO]] =
    withProject(req, pid, Role.Admin)((s, _) =>
      help.deleteGroup(pid, gid) *> activity.auditBy(s, "helpdesk.group.delete", pid) *> NoContent()
    )

  private def putProjectRequesterGroupMembers(req: Request[IO], pid: UUID, gid: UUID): IO[Response[IO]] =
    withProject(req, pid, Role.Admin)((_, _) =>
      body[GroupMemberReq](req)(r =>
        help.addGroupMember(pid, gid, r.userId).flatMap(_.fold(fail, _ => NoContent()))
      )
    )

  private def deleteProjectRequesterGroupMember(req: Request[IO], pid: UUID, gid: UUID, uid: UUID): IO[Response[IO]] =
    withProject(req, pid, Role.Admin)((_, _) => help.removeGroupMember(pid, gid, uid) *> NoContent())

  private def getTaskShares(req: Request[IO], id: String): IO[Response[IO]] =
    withTask(req, id, Role.View)((_, t, _) => help.shares(t.id, t.projectId).flatMap(Ok(_)))

  /** エージェントがメンションできる"ユーザ"（そのタスクを窓口で見られる人. ヘルプデスクでなければ空）。 */
  private def getTaskViewers(req: Request[IO], id: String): IO[Response[IO]] =
    withTask(req, id, Role.View)((_, t, _) =>
      help.project(t.projectId).flatMap {
        case Some(p) if p.helpdesk => help.viewers(t.id, param(req, "q")).flatMap(Ok(_))
        case _ => Ok(List.empty[UserBrief])
      }
    )

  private def putTaskShares(req: Request[IO], id: String): IO[Response[IO]] =
    withTask(req, id, Role.Edit)((s, t, _) =>
      body[TaskSharesReq](req) { r =>
        val op = Op(s)
        Telemetry.span("helpdesk.share", "task.id" -> t.id.toString)(help.setShares(
          t.id,
          t.projectId,
          r.groupIds,
          r.userIds,
          s.user.id,
          r.watch.getOrElse(true)
        )).flatMap {
          case Left(f) => fail(f)
          case Right(added) =>
            for {
              _ <- hub.touched(op, t, "shares")
              _ <- Metrics.count("skea.helpdesk.shares", "notify" -> r.notifyNew.toString)
              _ <- IO.whenA(r.notifyNew)(notifier.send(
                NotificationKind.Shared,
                added,
                Some(op.userId),
                t.projectId,
                Some(t.id),
                None,
                s"${t.key} が共有されました",
                t.title,
                s"/tasks/${t.key}",
                mail = NotifyMail.Extra(Some(t.key), Some(t.title))
              ))
              res <- help.shares(t.id, t.projectId).flatMap(Ok(_))
            } yield res
        }
      }
    )
}
