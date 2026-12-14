package skea.shared

import io.circe.*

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
final case class CommentReq(body: Json, internal: Option[Boolean] = None) derives Encoder.AsObject, Decoder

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
