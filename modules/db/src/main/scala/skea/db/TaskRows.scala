package skea.db

import io.circe.Json
import skea.shared.*

import java.time.{Instant, LocalDate}
import java.util.UUID

/** タスクの列そのもの（更新前後の比較・権限の確認に使う）。 */
final case class TaskCore(id: UUID,
                          projectId: UUID,
                          number: Long,
                          key: String,
                          parentId: Option[UUID],
                          title: String,
                          description: Option[Json],
                          statusId: UUID,
                          sprintId: Option[UUID],
                          assigneeId: Option[UUID],
                          reporterId: Option[UUID],
                          startDate: Option[LocalDate],
                          dueDate: Option[LocalDate],
                          rank: String,
                          version: Int,
                          resolvedAt: Option[Instant],
                          createdAt: Instant,
                          updatedAt: Instant,
                          priority: String,
                          taskType: String)

/** タスクの詳細の画面に出すもの一式。 */
final case class TaskDetailParts(task: TaskDto,
                                 core: TaskCore,
                                 ancestors: List[TaskRef],
                                 subtasks: List[TaskDto],
                                 watchers: List[UserBrief],
                                 links: List[TaskLinkDto],
                                 predecessors: List[TaskRef],
                                 successors: List[TaskRef],
                                 fields: Map[String, Json],
                                 commits: List[CommitDto],
                                 attachments: List[AttachmentDto],
                                 latestEventId: Long,
                                 pulls: List[PullLinkDto] = Nil,
                                 branches: List[BranchLinkDto] = Nil)

/** タスクの変更。None は「変えない」、Some(None) は「空にする」。 */
final case class TaskChanges(title: Option[String] = None,
                             description: Option[Option[(Json, String)]] = None,
                             statusId: Option[UUID] = None,
                             sprintId: Option[Option[UUID]] = None,
                             assigneeId: Option[Option[UUID]] = None,
                             reporterId: Option[Option[UUID]] = None,
                             parentId: Option[Option[UUID]] = None,
                             startDate: Option[Option[LocalDate]] = None,
                             dueDate: Option[Option[LocalDate]] = None,
                             labelIds: Option[List[UUID]] = None,
                             fields: Map[UUID, Option[Json]] = Map.empty,
                             rank: Option[String] = None,
                             expectedVersion: Option[Int] = None,
                             priority: Option[String] = None,
                             taskType: Option[String] = None) {
  def isEmpty: Boolean = this == TaskChanges(expectedVersion = expectedVersion)
}

/** 1つのフィールドの変更（変更履歴・Webhook・自動化に使う）。 */
final case class FieldChange(field: String, from: Json, to: Json)

final case class UpdateResult(before: TaskCore, after: TaskCore, changes: List[FieldChange])

/** 添付ファイルの行（権限の確認と配信に使う）。internal は内部メモに貼ったもの（窓口の"ユーザ"には出さない）。 */
final case class AttachmentRow(taskId: UUID,
                               key: String,
                               fileName: String,
                               contentType: String,
                               size: Long,
                               internal: Boolean)
