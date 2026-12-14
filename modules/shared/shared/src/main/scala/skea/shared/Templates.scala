package skea.shared

import io.circe.*
import io.circe.derivation.{Configuration, ConfiguredDecoder}

import java.util.UUID

// ------------------------------------------------------------------ テンプレート・繰り返しタスク

/**
 * タスクのテンプレート. title の {{date}}・{{month}} は作成日（2026-11-15・2026-11）に置き換える.
 * personal は個人のテンプレート（どのプロジェクトでも使える. ステータス・担当者・ラベル・カスタムフィールドは持たない）.
 */
final case class TemplateDto(id: UUID,
                             name: String,
                             title: String,
                             description: Option[Json],
                             statusId: Option[UUID],
                             assigneeId: Option[UUID],
                             labelIds: List[UUID],
                             fields: Map[String, Json],
                             subtasks: List[String],
                             dueInDays: Option[Int],
                             priority: Option[String],
                             taskType: Option[String],
                             personal: Boolean) derives Encoder.AsObject, Decoder
final case class TemplateReq(name: String,
                             title: String,
                             description: Option[Json] = None,
                             statusId: Option[UUID] = None,
                             assigneeId: Option[UUID] = None,
                             labelIds: List[UUID] = Nil,
                             fields: Map[String, Json] = Map.empty,
                             subtasks: List[String] = Nil,
                             dueInDays: Option[Int] = None,
                             priority: Option[String] = None,
                             taskType: Option[String] = None) derives Encoder.AsObject {

  /** 個人のテンプレートでは、プロジェクトに属する値（ステータス・担当者・ラベル・カスタムフィールド）を外す. */
  def personal: TemplateReq = copy(statusId = None, assigneeId = None, labelIds = Nil, fields = Map.empty)
}
object TemplateReq {
  private given Configuration = Configuration.default.withDefaults
  given Decoder[TemplateReq] = ConfiguredDecoder.derived[TemplateReq]
}

object Frequency {
  val Daily = "daily"
  val Weekly = "weekly"
  val Monthly = "monthly"
  val all: List[String] = List(Daily, Weekly, Monthly)
  def label(f: String): String = f match {
    case Daily => "毎日"
    case Weekly => "毎週"
    case Monthly => "毎月"
    case _ => f
  }
  val weekdays: List[String] = List("月", "火", "水", "木", "金", "土", "日")
}

/** 繰り返しタスク（テンプレートから決まった日に作る）. weekday は 1=月〜7=日、nextRun は yyyy-MM-dd. */
final case class RecurringDto(id: UUID,
                              templateId: UUID,
                              templateName: String,
                              frequency: String,
                              weekday: Option[Int],
                              monthday: Option[Int],
                              activeSprint: Boolean,
                              nextRun: String,
                              enabled: Boolean,
                              lastRunAt: Option[Timestamp],
                              lastTaskKey: Option[String])
  derives Encoder.AsObject, Decoder
final case class RecurringReq(templateId: UUID,
                              frequency: String,
                              weekday: Option[Int],
                              monthday: Option[Int],
                              activeSprint: Boolean,
                              enabled: Boolean,
                              startDate: Option[String]) derives Encoder.AsObject, Decoder
