package skea.api

import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import skea.shared.*

import java.util.UUID

/** 自動化のスケジュール: 次の実行の表示・今すぐ実行. DB を使う（ApiDbSuite）。 */
class AutomationSpec extends ApiDbSuite {

  withEnv("スケジュールの次の 10 回を返し、スケジュールのルールだけ今すぐ実行できる") { env =>
    val pkey = "A" + UUID.randomUUID().toString.filter(_.isLetter).toUpperCase.take(6)
    for {
      a <- env.user("自動化 一郎")
      (adm, at) = a
      _ <- env.users.update(adm.id, Some(true), None)
      p <- env.post(at, "/api/projects", CreateProjectReq(pkey, "自動化", None).asJson)
      pid = p._2.hcursor.get[UUID]("id").toOption.get
      sched = Json.obj(
        "freq" -> "monthly".asJson,
        "time" -> "22:00".asJson,
        "zone" -> "Asia/Tokyo".asJson,
        "dayOfMonth" -> 31.asJson
      )
      pv <- env.post(at, s"/api/projects/$pid/automations/schedule-preview", SchedulePreviewReq(sched).asJson)
      dto = pv._2.as[SchedulePreviewDto].toOption.get
      _ = assertEquals((dto.runs.size, dto.zone, dto.error), (10, "Asia/Tokyo", None))
      bad <- env.post(
        at,
        s"/api/projects/$pid/automations/schedule-preview",
        SchedulePreviewReq(Json.obj("freq" -> "weekly".asJson, "time" -> "09:00".asJson)).asJson
      )
      _ = assert(bad._2.as[SchedulePreviewDto].toOption.get.error.exists(_.contains("曜日")))
      actions =
        Json.arr(Json.obj("type" -> "create_task".asJson, "title" -> "月次処理：{{today+1 | date:yyyy-MM}}月分".asJson))
      r1 <- env.post(
        at,
        s"/api/projects/$pid/automations",
        RuleReq("月次処理", true, Json.obj("type" -> "scheduled".asJson, "schedule" -> sched), actions, None).asJson
      )
      rule = r1._2.as[RuleDto].toOption.get
      _ = assert(rule.nextRunAt.isDefined)
      run <- env.post(at, s"/api/automations/${rule.id}/run", Json.obj())
      _ = assertEquals((run._1, run._2.hcursor.get[Int]("queued").toOption), (Status.Accepted, Some(1)))
      r2 <- env.post(
        at,
        s"/api/projects/$pid/automations",
        RuleReq("作成時", true, Json.obj("type" -> "task_created".asJson), actions, None).asJson
      )
      other = r2._2.as[RuleDto].toOption.get
      no <- env.post(at, s"/api/automations/${other.id}/run", Json.obj())
      _ = assertEquals((no._1, no._2.hcursor.get[String]("code").toOption), (Status.BadRequest, Some("SKEA-5022")))
    } yield ()
  }
}
