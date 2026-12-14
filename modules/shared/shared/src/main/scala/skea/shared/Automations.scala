package skea.shared

import io.circe.*

import java.util.UUID

// ------------------------------------------------------------------ 自動化

final case class RuleDto(id: UUID,
                         name: String,
                         enabled: Boolean,
                         trigger: Json,
                         actions: Json,
                         runAs: Option[UserBrief],
                         incomingUrl: Option[String],
                         lastRunAt: Option[Timestamp],
                         createdAt: Timestamp,
                         nextRunAt: Option[Timestamp] = None,
                         scheduledRuns: Int = 0) derives Encoder.AsObject, Decoder

/** 定期トリガーの次の実行の一覧（画面の「次の 10 回」）. schedule はトリガーの schedule と同じ形 */
final case class SchedulePreviewReq(schedule: Json, ruleId: Option[UUID] = None) derives Encoder.AsObject, Decoder
final case class SchedulePreviewDto(runs: List[Timestamp], zone: String, error: Option[String] = None)
  derives Encoder.AsObject, Decoder
final case class RuleReq(name: String, enabled: Boolean, trigger: Json, actions: Json, runAs: Option[UUID])
  derives Encoder.AsObject, Decoder
final case class RunDto(id: UUID,
                        ruleId: UUID,
                        ruleName: String,
                        taskKey: Option[String],
                        status: String,
                        log: Json,
                        startedAt: Timestamp,
                        endedAt: Option[Timestamp]) derives Encoder.AsObject, Decoder

/** 手動トリガーのルール（タスク画面のボタン）. */
final case class ManualRuleDto(id: UUID, name: String) derives Encoder.AsObject, Decoder
