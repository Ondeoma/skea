package skea.shared

import io.circe.*

import java.util.UUID

// ------------------------------------------------------------------ プロジェクトをまたぐボード（/board）

/**
 * ボードのカード. category はステータスの区分（列）. editable は動かせるか（そのプロジェクトの編集権限）,
 * agent はエージェントとして見ているか（"ユーザ"として見ているものは窓口の画面で開く. 内部の項目は空にしてある）.
 */
final case class CrossCardDto(task: TaskDto,
                              projectKey: String,
                              projectName: String,
                              statusName: String,
                              statusColor: String,
                              category: String,
                              editable: Boolean,
                              agent: Boolean) derives Encoder.AsObject, Decoder

/** ボード. doneDays は完了の列に出す日数（完了してからの日数がそれ以内のものだけ）. */
final case class CrossBoardDto(cards: List[CrossCardDto], doneDays: Int, truncated: Boolean)
  derives Encoder.AsObject, Decoder

/**
 * カードの移動. category は移す列（ステータスの区分. 変えないなら None. そのプロジェクトの区分の最初のステータスにする）,
 * ids は移した後の列の並び（画面に出ているカード. 動かしたカードも含む）.
 */
final case class CrossMoveReq(taskId: UUID, category: Option[String], ids: List[UUID]) derives Encoder.AsObject, Decoder
