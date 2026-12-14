package skea.shared

import io.circe.*

import java.util.UUID

// ------------------------------------------------------------------ 変更履歴・同期

final case class EventDto(id: Long,
                          projectId: UUID,
                          taskId: Option[UUID],
                          taskKey: Option[String],
                          actor: Option[UserBrief],
                          via: String,
                          kind: String,
                          detail: Json,
                          at: Timestamp) derives Encoder.AsObject, Decoder
final case class ChangesDto(events: List[EventDto], latest: Long) derives Encoder.AsObject, Decoder

// ------------------------------------------------------------------ 通知

final case class NotificationDto(id: UUID,
                                 kind: String,
                                 projectKey: Option[String],
                                 taskId: Option[UUID],
                                 taskKey: Option[String],
                                 commentId: Option[UUID],
                                 actor: Option[UserBrief],
                                 title: String,
                                 body: String,
                                 at: Timestamp,
                                 read: Boolean)
  derives Encoder.AsObject, Decoder
final case class NotificationListDto(items: List[NotificationDto], unread: Int) derives Encoder.AsObject, Decoder
final case class MarkReadReq(ids: List[UUID]) derives Encoder.AsObject, Decoder
final case class UnreadDto(unread: Int, mentions: Int) derives Encoder.AsObject, Decoder
