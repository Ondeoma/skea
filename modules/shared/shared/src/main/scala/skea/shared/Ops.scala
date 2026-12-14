package skea.shared

import io.circe.*

// ------------------------------------------------------------------ 運用

final case class AuditDto(id: Long,
                          at: Timestamp,
                          actor: Option[UserBrief],
                          via: String,
                          action: String,
                          target: Option[String],
                          detail: Json) derives Encoder.AsObject, Decoder

final case class ClientConfigDto(devLogin: Boolean,
                                 version: String,
                                 attachments: Boolean,
                                 mail: Boolean,
                                 linkServices: List[String])
  derives Encoder.AsObject, Decoder
