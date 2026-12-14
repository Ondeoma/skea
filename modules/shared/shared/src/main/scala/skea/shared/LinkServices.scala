package skea.shared

import io.circe.*

import java.util.UUID

// ------------------------------------------------------------------ 外部サービスのリンク（skiwi のページ・skawau のファイルの名前を出す）

/** 管理者が設定したサービス. provider は skiwi・skawau、connected は自分が許可したか. */
final case class LinkServiceDto(provider: String, name: String, url: String, connected: Boolean)
  derives Encoder.AsObject, Decoder

/** リンク先の名前（ページのタイトル・ファイル名）と、前に付けるアイコン. */
final case class LinkTitleDto(id: UUID, title: String, icon: Option[String]) derives Encoder.AsObject, Decoder

/** 見られるものだけ. connected が false なら連携が切れている. */
final case class LinkTitlesDto(items: List[LinkTitleDto], connected: Boolean) derives Encoder.AsObject, Decoder
final case class LinkTitlesReq(ids: List[UUID]) derives Encoder.AsObject, Decoder
