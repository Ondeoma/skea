package skea.api

import cats.effect.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import skea.core.*
import skea.db.*
import skea.shared.*

import java.util.UUID

/**
 * プロジェクトのメンバーとグループの権限。プロジェクトの設定（/api/projects）と、システム管理者の管理画面（/api/admin/projects）で
 * 同じ処理を使う。管理画面では、自分がメンバーでないプロジェクトも扱えるが、返すのは名前とメンバーの設定だけ（中身は返さない）。
 */
final class ProjectMemberRoutes(projects: ProjectStore,
                                users: UserStore,
                                activity: ActivityStore,
                                val sessions: SessionAuth,
                                val access: ProjectAccess) extends RouteSupport {

  private type Handler = (AuthSession => IO[Response[IO]]) => IO[Response[IO]]

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "admin" / "projects" => getAdminProjects(req)
    case req @ PATCH -> Root / "api" / "admin" / "projects" / UuidVar(pid) => patchAdminProject(req, pid)
    case req @ GET -> Root / "api" / "projects" / UuidVar(pid) / "members" => getMembers(pid)(by(req, pid, Role.View))
    case req @ PUT -> Root / "api" / "projects" / UuidVar(pid) / "members" => putMember(req, pid)(by(req, pid))
    case req @ DELETE -> Root / "api" / "projects" / UuidVar(pid) / "members" / UuidVar(uid) =>
      deleteMember(pid, uid)(by(req, pid))
    case req @ GET -> Root / "api" / "projects" / UuidVar(pid) / "groups" => getGroups(pid)(by(req, pid))
    case req @ PUT -> Root / "api" / "projects" / UuidVar(pid) / "groups" => putGroup(req, pid)(by(req, pid))
    case req @ DELETE -> Root / "api" / "projects" / UuidVar(pid) / "groups" / UuidVar(gid) =>
      deleteGroup(pid, gid)(by(req, pid))
    case req @ GET -> Root / "api" / "admin" / "projects" / UuidVar(pid) / "members" => getMembers(pid)(sys(req, pid))
    case req @ PUT -> Root / "api" / "admin" / "projects" / UuidVar(pid) / "members" =>
      putMember(req, pid)(sys(req, pid))
    case req @ DELETE -> Root / "api" / "admin" / "projects" / UuidVar(pid) / "members" / UuidVar(uid) =>
      deleteMember(pid, uid)(sys(req, pid))
    case req @ GET -> Root / "api" / "admin" / "projects" / UuidVar(pid) / "groups" => getGroups(pid)(sys(req, pid))
    case req @ PUT -> Root / "api" / "admin" / "projects" / UuidVar(pid) / "groups" => putGroup(req, pid)(sys(req, pid))
    case req @ DELETE -> Root / "api" / "admin" / "projects" / UuidVar(pid) / "groups" / UuidVar(gid) =>
      deleteGroup(pid, gid)(sys(req, pid))
  }

  /** プロジェクトの権限で。 */
  private def by(req: Request[IO], pid: UUID, need: Role = Role.Admin): Handler =
    f => withProject(req, pid, need)((s, _) => f(s))

  /** システム管理者として（メンバーでなくてもよい. 絞り込んだ API キーは、その範囲だけ）。 */
  private def sys(req: Request[IO], pid: UUID): Handler = f =>
    admin(req)(s =>
      projects.find(pid).flatMap {
        case Some(_) if s.allowsProject(pid) => f(s)
        case _ => err(ErrorCode.ProjectNotFound)
      }
    )

  private def getAdminProjects(req: Request[IO]): IO[Response[IO]] =
    admin(req)(s => projects.adminList(s).map(_.filter(p => s.allowsProject(p.id))).flatMap(Ok(_)))

  private def patchAdminProject(req: Request[IO], pid: UUID): IO[Response[IO]] = sys(req, pid)(s =>
    body[ArchiveProjectReq](req)(r =>
      projects.setArchived(pid, r.archived) *> activity.auditBy(s, "project.update", pid, r.asJson) *> NoContent()
    )
  )

  private def getMembers(pid: UUID)(h: Handler): IO[Response[IO]] = h(_ => projects.members(pid).flatMap(Ok(_)))

  private def putMember(req: Request[IO], pid: UUID)(h: Handler): IO[Response[IO]] = h(s =>
    body[SetMemberReq](req)(r =>
      withRole(pid, r.role)(role =>
        users.find(r.userId).flatMap {
          case None => err(ErrorCode.UserNotFound)
          case Some(_) => projects.setMember(pid, r.userId, role) *>
              activity.auditBy(
                s,
                "project.member.set",
                pid,
                Json.obj("userId" -> r.userId.asJson, "role" -> r.role.asJson)
              ) *> NoContent()
        }
      )
    )
  )

  private def deleteMember(pid: UUID, uid: UUID)(h: Handler): IO[Response[IO]] = h(s =>
    projects.removeMember(pid, uid) *>
      activity.auditBy(s, "project.member.remove", pid, Json.obj("userId" -> uid.asJson)) *> NoContent()
  )

  private def getGroups(pid: UUID)(h: Handler): IO[Response[IO]] = h(_ => projects.groupRoles(pid).flatMap(Ok(_)))

  private def putGroup(req: Request[IO], pid: UUID)(h: Handler): IO[Response[IO]] = h(s =>
    body[SetGroupRoleReq](req)(r =>
      withRole(pid, r.role)(role =>
        r.groupName.trim match {
          case "" => err(ErrorCode.GroupNameRequired)
          case g => users.groupByName(g).flatMap(gid => projects.setGroupRole(pid, gid, role)) *>
              activity.auditBy(
                s,
                "project.group.set",
                pid,
                Json.obj("group" -> g.asJson, "role" -> r.role.asJson)
              ) *> NoContent()
        }
      )
    )
  )

  private def deleteGroup(pid: UUID, gid: UUID)(h: Handler): IO[Response[IO]] = h(s =>
    projects.removeGroupRole(pid, gid) *>
      activity.auditBy(s, "project.group.remove", pid, Json.obj("groupId" -> gid.asJson)) *> NoContent()
  )

  /** 権限の名前を確かめる。"ユーザ"（requester）は、ヘルプデスクのプロジェクトでだけ付けられる。 */
  private def withRole(pid: UUID, name: String)(f: Role => IO[Response[IO]]): IO[Response[IO]] =
    Role.parse(name) match {
      case None => err(ErrorCode.MemberRoleInvalid)
      case Some(role) if role.isAgent => f(role)
      case Some(role) => projects.dto(pid, role).map(_.exists(_.helpdesk))
          .ifM(f(role), err(ErrorCode.MemberRequesterNeedsHelpdesk))
    }
}
