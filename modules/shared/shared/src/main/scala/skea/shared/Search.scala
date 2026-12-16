package skea.shared

import io.circe.*
import io.circe.derivation.{Configuration, ConfiguredDecoder}

import java.util.UUID

// ------------------------------------------------------------------ 検索

final case class SearchHitDto(task: TaskDto, projectKey: String, snippet: Option[String], fuzzy: Boolean)
  derives Encoder.AsObject, Decoder
final case class SearchResultDto(hits: List[SearchHitDto], total: Int, error: Option[String]) derives Encoder.AsObject,
    Decoder
final case class SavedFilterDto(id: UUID, name: String, query: String) derives Encoder.AsObject, Decoder
final case class SavedFilterReq(name: String, query: String) derives Encoder.AsObject, Decoder

/** ボードの絞り込み条件（空文字はその条件なし）. who は "me"・"none"・ユーザーID、label はラベルID、due は overdue・today・week・none. */
final case class BoardCond(q: String = "",
                           who: String = "",
                           label: String = "",
                           priority: String = "",
                           taskType: String = "",
                           due: String = "",
                           origin: String = "")
  derives Encoder.AsObject {
  def isEmpty: Boolean = this == BoardCond()
}
object BoardCond {
  private given Configuration = Configuration.default.withDefaults
  given Decoder[BoardCond] = ConfiguredDecoder.derived[BoardCond]
  val dues: List[(String, String)] = List("overdue" -> "期限切れ", "today" -> "今日まで", "week" -> "7日以内", "none" -> "期日なし")

  /** ヘルプデスク: 問い合わせとして作られたタスクか、エージェントが自分で作ったタスクか. */
  val origins: List[(String, String)] = List("inquiry" -> "📨 問い合わせだけ", "agent" -> "エージェントのタスクだけ")
  def originOk(origin: String, inquiry: Boolean): Boolean = origin match {
    case "inquiry" => inquiry
    case "agent" => !inquiry
    case _ => true
  }
}

/** 保存したボードの絞り込み. shared はプロジェクトで共有, mine は自分が作ったもの（消せる）. */
final case class BoardFilterDto(id: UUID, name: String, cond: BoardCond, shared: Boolean, mine: Boolean)
  derives Encoder.AsObject, Decoder
final case class BoardFilterReq(name: String, cond: BoardCond, shared: Boolean) derives Encoder.AsObject, Decoder
