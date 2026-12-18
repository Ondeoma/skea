package skea.api

import sbirds.shared.AppError

import cats.effect.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import skea.core.*
import skea.db.*
import skea.shared.*

/**
 * プロジェクトをまたぐボード（/board）。参加しているすべてのプロジェクトのタスクを、ステータスの区分の列に並べる。
 * エージェントのプロジェクトはすべてのタスク、"ユーザ"のプロジェクトは自分に見える問い合わせだけ（内部の項目は空にする）。
 * 列の中の並び（優先順位）は全員で共有し、編集権限のあるプロジェクトのタスクだけを動かせる。
 */
final class CrossBoardRoutes(store: CrossBoardStore,
                             projects: ProjectStore,
                             svc: TaskService,
                             val sessions: SessionAuth,
                             val access: ProjectAccess) extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "cross-board" => getBoard(req)
    case req @ POST -> Root / "api" / "cross-board" / "move" => postMove(req)
  }

  /** 完了の列に出す日数・カードの上限・一度に並べ替えられる列のカードの数。 */
  private val DoneDays = 14
  private val Limit = 2000
  private val MaxColumn = 1000

  private def getBoard(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s =>
      projects.memberships(s).flatMap { ms =>
        val (agentPs, requesterPs) = ms.partition(_._2.isAgent)
        store.rows(agentPs.keys.toList, requesterPs.keys.toList, s.user.id, DoneDays, Limit + 1).flatMap { rows =>
          store.cards(rows.take(Limit)).flatMap { cs =>
            Ok(CrossBoardDto(
              cs.map { (r, t) =>
                val role = ms.get(t.projectId)
                val agent = role.exists(_.isAgent)
                CrossCardDto(
                  if agent then t else forRequester(t),
                  r.projectKey,
                  r.projectName,
                  r.statusName,
                  r.statusColor,
                  r.category,
                  role.exists(_ >= Role.Edit),
                  agent
                )
              },
              DoneDays,
              rows.size > Limit
            ))
          }
        }
      }
    )

  /** "ユーザ"に見せるカード（作業時間・ラベル・スプリント・優先度・コメント数（内部のものを含む）は出さない）。 */
  private def forRequester(t: TaskDto): TaskDto =
    t.copy(
      sprintId = None,
      spentMinutes = 0,
      labelIds = Nil,
      commentCount = 0,
      subtaskCount = 0,
      doneSubtaskCount = 0,
      priority = Priority.Medium
    )

  private def postMove(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s =>
      body[CrossMoveReq](req) { r =>
        val ids = r.ids.distinct
        if ids.isEmpty || ids.size > MaxColumn || !ids.contains(r.taskId) ||
          r.category.exists(c => !StatusCategory.all.contains(c))
        then err(ErrorCode.CrossBoardMoveInvalid)
        else
          respond(access.task(s, r.taskId.toString, Role.Edit)) { (t, _) =>
            respond(r.category.fold(IO.pure(Right(())))(changeStatus(Op(s), t, _)))(_ =>
              rerank(s, ids, r.taskId) *> NoContent()
            )
          }
      }
    )

  /** 列（区分）を移したら、そのプロジェクトの、その区分の最初のステータスにする（同じ区分なら変えない）。 */
  private def changeStatus(op: Op, t: TaskCore, category: String): Res[Unit] =
    projects.statuses(t.projectId).flatMap { sts =>
      if sts.find(_.id == t.statusId).exists(_.category == category) then IO.pure(Right(()))
      else
        sts.find(_.category == category) match {
          case None => IO.pure(Left(AppError(ErrorCode.CrossBoardNoStatus)))
          case Some(st) => svc.move(op, t, MoveTaskReq(Some(st.id), None, None, None, None)).map(_.map(_ => ()))
        }
    }

  /** 並び順を書く（編集権限のあるプロジェクトのタスクだけを並べ替える）。 */
  private def rerank(s: AuthSession, ids: List[java.util.UUID], moved: java.util.UUID): IO[Unit] =
    projects.memberships(s).flatMap { ms =>
      store.ranks(ids).flatMap { m =>
        val mine = ids.filter(id => m.get(id).exists(x => ms.get(x._1).exists(_ >= Role.Edit)))
        store.setRanks(CrossBoardStore.plan(mine, moved, m.view.mapValues(_._2).toMap))
      }
    }
}
