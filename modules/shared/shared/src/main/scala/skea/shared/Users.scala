package skea.shared

import io.circe.*

import java.util.UUID

// ------------------------------------------------------------------ ユーザー

final case class UserBrief(id: UUID, name: String, avatarUrl: Option[String]) derives Encoder.AsObject, Decoder

final case class UserDto(id: UUID,
                         name: String,
                         email: Option[String],
                         avatarUrl: Option[String],
                         isAdmin: Boolean,
                         disabled: Boolean,
                         lastLoginAt: Option[Timestamp],
                         groups: List[String],
                         idpRevoked: Boolean = false) derives Encoder.AsObject, Decoder

final case class MeDto(
  id: UUID,
  name: String,
  email: Option[String],
  avatarUrl: Option[String],
  isAdmin: Boolean,
  timezone: String,
  via: String,
  scopes: List[String],
  /** sbirds のアプリの表示名（slug → 名前. sruru の ID トークンから. 自身は "_self"） */
  appNames: Map[String, String] = Map.empty,
  /** アイコンを sruru と連携している（変えると sruru とほかのサービスのアイコンも変わる） */
  avatarSynced: Boolean = false) derives Encoder.AsObject, Decoder

final case class UpdateMeReq(name: Option[String], timezone: Option[String]) derives Encoder.AsObject, Decoder

final case class UpdateUserReq(isAdmin: Option[Boolean], disabled: Option[Boolean]) derives Encoder.AsObject, Decoder

/** 通知の種類ごとに、メール・チャット（stui）にも送るか. */
final case class NotifyPrefDto(kind: String, email: Boolean, chat: Boolean) derives Encoder.AsObject, Decoder

// ------------------------------------------------------------------ APIキー

final case class ApiKeyDto(id: UUID,
                           name: String,
                           prefix: String,
                           scopes: List[String],
                           projectIds: Option[List[UUID]],
                           createdAt: Timestamp,
                           expiresAt: Option[Timestamp],
                           lastUsedAt: Option[Timestamp]) derives Encoder.AsObject, Decoder
final case class CreateApiKeyReq(name: String,
                                 scopes: List[String],
                                 projectIds: Option[List[UUID]],
                                 expiresInDays: Option[Int])
  derives Encoder.AsObject, Decoder
final case class CreatedApiKeyDto(key: String, info: ApiKeyDto) derives Encoder.AsObject, Decoder

// ------------------------------------------------------------------ エージェント専用アカウント（管理者が作る、ログインしないアカウント）

/** エージェント専用アカウントのキー（失効したものも出す。ハッシュは出さない）. */
final case class AgentKeyDto(id: UUID,
                             name: String,
                             prefix: String,
                             scopes: List[String],
                             createdAt: Timestamp,
                             lastUsedAt: Option[Timestamp],
                             expiresAt: Option[Timestamp],
                             revoked: Boolean) derives Encoder.AsObject, Decoder
final case class AgentAccountDto(id: UUID,
                                 name: String,
                                 disabled: Boolean,
                                 createdAt: Timestamp,
                                 keys: List[AgentKeyDto])
  derives Encoder.AsObject, Decoder
final case class CreateAgentReq(name: String) derives Encoder.AsObject, Decoder
final case class UpdateAgentReq(name: Option[String], disabled: Option[Boolean]) derives Encoder.AsObject, Decoder
