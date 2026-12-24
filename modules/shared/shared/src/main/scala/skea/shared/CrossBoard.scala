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

/** プロジェクトのステータス（ボードの列の並びの元. statuses はそのプロジェクトの並びの順）. */
final case class CrossStatusDto(name: String, category: String, color: String) derives Encoder.AsObject, Decoder
final case class CrossProjectDto(key: String, name: String, statuses: List[CrossStatusDto]) derives Encoder.AsObject,
    Decoder

/**
 * ボード. doneDays は完了の列に出す日数（完了してからの日数がそれ以内のものだけ）.
 * projects は参加しているプロジェクト（列は、そのステータスを名前でまとめて並べる. CrossBoard.columns）.
 */
final case class CrossBoardDto(cards: List[CrossCardDto],
                               doneDays: Int,
                               truncated: Boolean,
                               projects: List[CrossProjectDto] = Nil) derives Encoder.AsObject, Decoder

/** ボードの列. key は名前を比べるためのキー（CrossBoard.key）, category・color は最初に出てきたプロジェクトのもの. */
final case class CrossColumn(key: String, name: String, category: String, color: String)

object CrossBoard {

  /** 列の名前を比べるキー（前後の空白と、英字の大小は問わない）. */
  def key(name: String): String = name.trim.toLowerCase

  /**
   * 各プロジェクトのステータスの並びを、名前が同じものを 1 つの列にまとめて並べる.
   * 前のプロジェクトの並びを保ち、まだ無い列は、そのプロジェクトで直前にある列のすぐ後ろに入れる
   * （どのプロジェクトの中の順も、できるだけそのまま残る）.
   */
  def columns(projects: List[List[CrossStatusDto]]): List[CrossColumn] =
    projects.foldLeft(Vector.empty[CrossColumn]) { (cols, sts) =>
      sts.foldLeft((cols, -1)) { case ((acc, prev), st) =>
        val k = key(st.name)
        acc.indexWhere(_.key == k) match {
          case -1 =>
            val at = prev + 1
            (acc.patch(at, List(CrossColumn(k, st.name.trim, st.category, st.color)), 0), at)
          case i => (acc, i.max(prev))
        }
      }._1
    }.toList
}

/**
 * カードの移動. status は移す列（ステータスの名前. そのプロジェクトの同じ名前のステータスにする. 変えないなら None）,
 * category は前の形（ステータスの区分. そのプロジェクトの区分の最初のステータスにする）,
 * ids は移した後の列の並び（画面に出ているカード. 動かしたカードも含む）.
 */
final case class CrossMoveReq(taskId: UUID, category: Option[String], ids: List[UUID], status: Option[String] = None)
  derives Encoder.AsObject, Decoder
