package skea.shared

import io.circe.*

import java.util.UUID

// ------------------------------------------------------------------ プロジェクト

final case class ProjectDto(id: UUID,
                            key: String,
                            name: String,
                            description: String,
                            lead: Option[UserBrief],
                            archived: Boolean,
                            role: String,
                            createdAt: Timestamp,
                            helpdesk: Boolean,
                            helpdeskManualSprints: Boolean = false,
                            // コメントがこの数を超えたら古いものを畳む（0 なら畳まない）
                            commentFold: Int = 5,
                            // メンバー（ヘルプデスクではエージェント）が、自分のコメントを編集・削除できるか
                            commentEdit: Boolean = true,
                            commentDelete: Boolean = true) derives Encoder.AsObject, Decoder {

  /** すべてのタスクを 1 つのアクティブスプリントに置くヘルプデスク（バックログ・スプリントの操作を出さない）. */
  def fixedSprint: Boolean = helpdesk && !helpdeskManualSprints
}

/** 管理画面のプロジェクト（自分がメンバーでないものも）. hasAdmin: 管理の権限を持つ人がいるか. visible: 自分も通常の画面で見えるか. */
final case class AdminProjectDto(id: UUID,
                                 key: String,
                                 name: String,
                                 lead: Option[UserBrief],
                                 archived: Boolean,
                                 createdAt: Timestamp,
                                 helpdesk: Boolean,
                                 people: Int,
                                 groups: Int,
                                 hasAdmin: Boolean,
                                 visible: Boolean) derives Encoder.AsObject, Decoder
final case class ArchiveProjectReq(archived: Boolean) derives Encoder.AsObject, Decoder
final case class CreateProjectReq(key: String, name: String, description: Option[String]) derives Encoder.AsObject,
    Decoder
final case class UpdateProjectReq(name: Option[String],
                                  description: Option[String],
                                  leadId: Option[UUID],
                                  archived: Option[Boolean],
                                  commentFold: Option[Int] = None,
                                  commentEdit: Option[Boolean] = None,
                                  commentDelete: Option[Boolean] = None)
  derives Encoder.AsObject, Decoder
final case class ReorderReq(ids: List[UUID]) derives Encoder.AsObject, Decoder

final case class MemberDto(user: UserBrief, role: String) derives Encoder.AsObject, Decoder

/**
 * まとめてメンションする宛先. id は "g:<グループID>"（グループ）か "r:admin"・"r:edit"・"r:all"（プロジェクトの役割）.
 * count はそのプロジェクトで届く人数.
 */
final case class MentionGroupDto(id: String, name: String, count: Int) derives Encoder.AsObject, Decoder
final case class SetMemberReq(userId: UUID, role: String) derives Encoder.AsObject, Decoder
final case class GroupRoleDto(groupId: UUID, groupName: String, role: String) derives Encoder.AsObject, Decoder
final case class SetGroupRoleReq(groupName: String, role: String) derives Encoder.AsObject, Decoder

final case class StatusDto(id: UUID, name: String, category: String, color: String, position: Int)
  derives Encoder.AsObject, Decoder
final case class StatusReq(name: String, category: String, color: Option[String]) derives Encoder.AsObject, Decoder

final case class LabelDto(id: UUID, name: String, color: String) derives Encoder.AsObject, Decoder
final case class LabelReq(name: String, color: Option[String]) derives Encoder.AsObject, Decoder

/** カスタムフィールド. helpForm ならヘルプデスクの窓口の「新しい問い合わせ」に出し（helpHint はその入力のヒント）、"ユーザ"に値を見せる. */
final case class CustomFieldDto(id: UUID,
                                name: String,
                                kind: String,
                                options: List[String],
                                required: Boolean,
                                position: Int,
                                helpForm: Boolean = false,
                                helpHint: String = "",
                                scmKey: Boolean = false) derives Encoder.AsObject, Decoder
final case class CustomFieldReq(name: String,
                                kind: String,
                                options: List[String],
                                required: Boolean,
                                helpForm: Option[Boolean] = None,
                                helpHint: Option[String] = None,
                                scmKey: Option[Boolean] = None) derives Encoder.AsObject, Decoder

final case class SprintDto(id: UUID,
                           projectId: UUID,
                           name: String,
                           goal: String,
                           state: String,
                           startDate: Option[String],
                           endDate: Option[String],
                           position: Int,
                           completedAt: Option[Timestamp]) derives Encoder.AsObject, Decoder
final case class SprintReq(name: String, goal: Option[String], startDate: Option[String], endDate: Option[String])
  derives Encoder.AsObject, Decoder

/** スプリントの完了. 未完了のタスクの移動先（None ならバックログ）. */
final case class CompleteSprintReq(moveTo: Option[UUID]) derives Encoder.AsObject, Decoder

/** プロジェクトの画面で使う設定一式（1回で取得する）. */
final case class ProjectMetaDto(project: ProjectDto,
                                statuses: List[StatusDto],
                                labels: List[LabelDto],
                                sprints: List[SprintDto],
                                fields: List[CustomFieldDto],
                                members: List[MemberDto],
                                latestEventId: Long,
                                layout: FormLayoutDto = FormLayoutDto()) derives Encoder.AsObject, Decoder
