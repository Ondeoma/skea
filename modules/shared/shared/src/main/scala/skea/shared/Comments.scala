package skea.shared

import io.circe.*
import io.circe.derivation.{Configuration, ConfiguredDecoder, ConfiguredEncoder}

import java.util.UUID

// ------------------------------------------------------------------ コメント・作業時間

final case class CommentDto(id: UUID,
                            taskId: UUID,
                            author: Option[UserBrief],
                            body: Json,
                            html: String,
                            via: String,
                            createdAt: Timestamp,
                            updatedAt: Timestamp,
                            reactions: List[ReactionDto],
                            internal: Boolean) derives Encoder.AsObject, Decoder

/** internal はエージェントだけに見える内部コメント（ヘルプデスク）. */
/**
 * コメントの投稿. createdAt（日時）・author（作成者の ID・名前・メール）・notify（false なら通知・メンションを出さない）は、
 * プロジェクトの管理者だけが指定できる（移行のため. 監査ログに残す）.
 */
final case class CommentReq(body: Json,
                            internal: Option[Boolean] = None,
                            createdAt: Option[String] = None,
                            author: Option[String] = None,
                            notifyUsers: Option[Boolean] = None)
object CommentReq {
  // JSON では notifyUsers を notify と書く（Scala では Object.notify とぶつかるため名前を変えている）
  private given Configuration =
    Configuration.default.withDefaults.withTransformMemberNames(n => if n == "notifyUsers" then "notify" else n)
  given Decoder[CommentReq] = ConfiguredDecoder.derived[CommentReq]
  given Encoder.AsObject[CommentReq] = ConfiguredEncoder.derived[CommentReq]
}

/** コメントの下書き（ユーザー＋タスクごと）. */
final case class DraftDto(body: Json, updatedAt: Timestamp) derives Encoder.AsObject, Decoder

final case class WorklogDto(id: UUID,
                            taskId: UUID,
                            taskKey: String,
                            taskTitle: String,
                            projectId: UUID,
                            user: UserBrief,
                            workDate: String,
                            minutes: Int,
                            note: String,
                            createdAt: Timestamp) derives Encoder.AsObject, Decoder
final case class WorklogReq(workDate: String, minutes: Int, note: Option[String]) derives Encoder.AsObject, Decoder
