package skea.shared

import io.circe.*
import io.circe.derivation.{Configuration, ConfiguredDecoder}

import java.util.UUID

// ------------------------------------------------------------------ タスク

/** 一覧・カンバン・ガントで使うタスクの要約. inquiry はヘルプデスクの問い合わせとして作られたもの（窓口・代理の起票・MCP）. */
final case class TaskDto(id: UUID,
                         key: String,
                         projectId: UUID,
                         parentId: Option[UUID],
                         title: String,
                         statusId: UUID,
                         sprintId: Option[UUID],
                         assignee: Option[UserBrief],
                         reporter: Option[UserBrief],
                         startDate: Option[String],
                         dueDate: Option[String],
                         spentMinutes: Int,
                         rank: String,
                         labelIds: List[UUID],
                         subtaskCount: Int,
                         doneSubtaskCount: Int,
                         commentCount: Int,
                         version: Int,
                         createdAt: Timestamp,
                         updatedAt: Timestamp,
                         resolvedAt: Option[Timestamp],
                         priority: String,
                         taskType: String,
                         inquiry: Boolean = false) derives Encoder.AsObject, Decoder

/** 別のタスクへの参照（リンク・親など）. */
final case class TaskRef(id: UUID, key: String, title: String, statusName: String, statusCategory: String)
  derives Encoder.AsObject, Decoder

/**
 * タスクIDから引いたタスク（POST /api/tasks/lookup）. key は問い合わせたタスクID、currentKey は今のタスクID
 * （別のプロジェクトへ移したタスクは、前のタスクIDでも引ける）.
 */
final case class TaskLookupDto(key: String,
                               currentKey: String,
                               title: String,
                               taskType: String,
                               status: TaskLookupStatus) derives Encoder.AsObject, Decoder
final case class TaskLookupStatus(name: String, category: String, color: String) derives Encoder.AsObject, Decoder
final case class TaskLookupResult(tasks: List[TaskLookupDto]) derives Encoder.AsObject, Decoder

final case class TaskLinkDto(id: UUID,
                             kind: String,
                             target: Option[TaskRef],
                             url: Option[String],
                             title: String,
                             createdAt: Timestamp) derives Encoder.AsObject, Decoder
final case class CreateLinkReq(kind: String, targetKey: Option[String], url: Option[String], title: Option[String])
  derives Encoder.AsObject, Decoder

final case class DependencyDto(predecessorId: UUID, successorId: UUID, kind: String) derives Encoder.AsObject, Decoder
final case class CreateDependencyReq(predecessorKey: String, kind: Option[String]) derives Encoder.AsObject, Decoder

final case class CommitDto(repoName: String,
                           provider: String,
                           sha: String,
                           message: String,
                           url: String,
                           author: String,
                           branch: Option[String],
                           committedAt: Timestamp) derives Encoder.AsObject, Decoder

/** タスクにリンクしたブランチ（名前にタスクIDがあるもの）。deleted は消されたブランチ。 */
final case class BranchLinkDto(repoName: String,
                               provider: String,
                               name: String,
                               url: String,
                               deleted: Boolean,
                               updatedAt: Timestamp) derives Encoder.AsObject, Decoder

/** タスクにリンクしたプルリクエスト。state は open・closed・merged、ciState は先頭のコミットの CI の結果。 */
final case class PullLinkDto(repoName: String,
                             provider: String,
                             number: Int,
                             title: String,
                             url: String,
                             state: String,
                             branch: Option[String],
                             ciState: Option[String],
                             ciUrl: Option[String],
                             updatedAt: Timestamp) derives Encoder.AsObject, Decoder

final case class AttachmentDto(id: UUID,
                               fileName: String,
                               size: Long,
                               contentType: String,
                               createdBy: Option[UserBrief],
                               createdAt: Timestamp,
                               url: String,
                               internal: Boolean = false) derives Encoder.AsObject, Decoder

final case class TaskDetailDto(task: TaskDto,
                               description: Option[Json],
                               descriptionHtml: String,
                               ancestors: List[TaskRef],
                               subtasks: List[TaskDto],
                               watchers: List[UserBrief],
                               watching: Boolean,
                               links: List[TaskLinkDto],
                               predecessors: List[TaskRef],
                               successors: List[TaskRef],
                               fields: Map[String, Json],
                               commits: List[CommitDto],
                               attachments: List[AttachmentDto],
                               role: String,
                               latestEventId: Long,
                               pulls: List[PullLinkDto] = Nil,
                               branches: List[BranchLinkDto] = Nil) derives Encoder.AsObject, Decoder

final case class CreateTaskReq(title: String,
                               description: Option[Json] = None,
                               statusId: Option[UUID] = None,
                               sprintId: Option[UUID] = None,
                               assigneeId: Option[UUID] = None,
                               reporterId: Option[UUID] = None,
                               parentId: Option[UUID] = None,
                               startDate: Option[String] = None,
                               dueDate: Option[String] = None,
                               labelIds: List[UUID] = Nil,
                               fields: Map[String, Json] = Map.empty,
                               priority: Option[String] = None,
                               taskType: Option[String] = None) derives Encoder.AsObject

object CreateTaskReq {

  /** 省いたキーは既定値（labelIds・fields は空）にする. */
  private given Configuration = Configuration.default.withDefaults
  given Decoder[CreateTaskReq] = ConfiguredDecoder.derived[CreateTaskReq]
}

/**
 * タスクの更新は JSON のオブジェクトで、変えるキーだけを送る（null は「空にする」）.
 * キー: title, description, statusId, sprintId, assigneeId, reporterId, parentId, startDate, dueDate,
 * labelIds, fields（{フィールドID: 値}. 値が null なら削除）. version を付けると楽観ロックで競合を検出する.
 */
object TaskPatch {
  val keys: List[String] = List(
    "title",
    "description",
    "statusId",
    "sprintId",
    "assigneeId",
    "reporterId",
    "parentId",
    "startDate",
    "dueDate",
    "labelIds",
    "fields",
    "priority",
    "taskType"
  )

  /** フィールド名の表示（変更履歴・通知）. */
  def label(field: String): String = field match {
    case "title" => "タイトル"
    case "description" => "説明"
    case "statusId" => "ステータス"
    case "sprintId" => "スプリント"
    case "assigneeId" => "担当者"
    case "reporterId" => "報告者"
    case "parentId" => "親タスク"
    case "startDate" => "開始日"
    case "dueDate" => "期日"
    case "labelIds" => "ラベル"
    case "priority" => "優先度"
    case "taskType" => "種類"
    case "links" => "リンク"
    case "dependencies" => "依存関係"
    case "attachments" => "添付ファイル"
    case f if f.startsWith("fields.") => "カスタムフィールド"
    case other => other
  }
}

/** カンバン・バックログでの移動. afterId / beforeId の間に入れる. toBacklog ならスプリントから外す. */
final case class MoveTaskReq(statusId: Option[UUID],
                             sprintId: Option[UUID],
                             toBacklog: Option[Boolean],
                             afterId: Option[UUID],
                             beforeId: Option[UUID]) derives Encoder.AsObject, Decoder

/** 別のプロジェクトへの移動（サブタスクも一緒に移る）. statusId を省くと、同じ名前か同じ区分のステータスになる. */
final case class TransferTaskReq(projectId: UUID, statusId: Option[UUID] = None, version: Option[Int] = None)
  derives Encoder.AsObject, Decoder

/**
 * 別のプロジェクトへ移すと変わること（移す前の確認）. subtasks は一緒に移るサブタスクの数, statusId は移した後のステータス,
 * newLabels は移す先に作るラベル, lostFields は値を引き継げないフィールド, lostAssignees は担当から外れる人,
 * parent は親タスクから外れるか, dependencies は消える依存関係, watchers・shares は外れるウォッチャー・共有の数,
 * hidden は、窓口へ移すので内部にするコメント・添付の数.
 */
final case class TransferPreviewDto(subtasks: Int,
                                    statusId: UUID,
                                    newLabels: List[String],
                                    lostFields: List[String],
                                    lostAssignees: List[String],
                                    parent: Boolean,
                                    dependencies: Int,
                                    watchers: Int,
                                    shares: Int,
                                    hidden: Int) derives Encoder.AsObject, Decoder

/** コメント・添付を、窓口の"ユーザ"に見せない（内部）か、見せる（公開）か. */
final case class InternalReq(internal: Boolean) derives Encoder.AsObject, Decoder

/** 一括更新. patch は全タスクに同じ変更（TaskPatch）. addLabelIds・removeLabelIds は、各タスクのラベルに足す・外す（ほかのラベルは残す） */
final case class BulkUpdateReq(taskIds: List[UUID],
                               patch: Json = Json.obj(),
                               addLabelIds: List[UUID] = Nil,
                               removeLabelIds: List[UUID] = Nil) derives Encoder.AsObject
object BulkUpdateReq {
  private given Configuration = Configuration.default.withDefaults
  given Decoder[BulkUpdateReq] = ConfiguredDecoder.derived[BulkUpdateReq]
}

/** 一括削除（子タスクも消える. 1 件ずつ消すときと同じ） */
final case class BulkDeleteReq(taskIds: List[UUID]) derives Encoder.AsObject, Decoder

/** ボード. epics は、タスクごとの属するエピック（自分か、一番近い祖先のエピック. ボードの「エピックごとに区切る」）. */
final case class BoardDto(sprint: Option[SprintDto], tasks: List[TaskDto], epics: Map[UUID, TaskRef] = Map.empty)
  derives Encoder.AsObject, Decoder
final case class BacklogDto(sprints: List[SprintDto], tasks: List[TaskDto]) derives Encoder.AsObject, Decoder
final case class GanttDto(tasks: List[TaskDto], dependencies: List[DependencyDto], milestones: List[MilestoneDto])
  derives Encoder.AsObject, Decoder

/** ガントチャートの目印（リリース日など. タスクには紐付かない）. date は yyyy-MM-dd. */
final case class MilestoneDto(id: UUID, name: String, date: String, color: String) derives Encoder.AsObject, Decoder
final case class MilestoneReq(name: String, date: String, color: Option[String]) derives Encoder.AsObject, Decoder
