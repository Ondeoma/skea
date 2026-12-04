package skea.core

import io.circe.ACursor

import java.time.*
import java.time.temporal.{ChronoUnit, TemporalAdjusters}

/**
 * 自動化の定期トリガーのスケジュール（Jira の自動化の「スケジュール時」と同じ項目）.
 *
 * freq: daily（毎日）・weekly（毎週. days の曜日）・weekdays（平日）・monthly（毎月）・custom（every unit ごと）.
 * 毎月は monthly = "day"（dayOfMonth 日. 月にない日はその月の末日）か "weekday"（第 nth の weekday 曜日. nth = -1 は最終）.
 * カスタムの unit: minute・hour（time は使わない）・day・week（days の曜日）・month（毎月と同じ指定）. 数えはじめは start（なければ anchor）.
 * start より前・endDate の翌日以降・maxRuns 回を超えては動かない. 曜日は 1（月）〜 7（日）.
 */
final case class Schedule(freq: String,
                          time: LocalTime,
                          zone: Option[ZoneId] = None,
                          days: List[Int] = Nil,
                          monthly: String = "day",
                          dayOfMonth: Int = 1,
                          nth: Int = 1,
                          weekday: Int = 1,
                          every: Int = 1,
                          unit: String = "day",
                          start: Option[LocalDateTime] = None,
                          endDate: Option[LocalDate] = None,
                          maxRuns: Option[Int] = None) {

  /** after より後の、最初の実行の時刻（anchor: 数えはじめの既定. ルールを作った時刻など）. なければ None（終わった）. */
  def next(after: Instant, anchor: Instant, defaultZone: ZoneId): Option[Instant] = {
    val z = zone.getOrElse(defaultZone)
    val startAt = start.map(_.atZone(z).toInstant)
    val from = startAt.filter(_.isAfter(after)).map(_.minusSeconds(1)).getOrElse(after)
    val found =
      if freq == "custom" && (unit == "minute" || unit == "hour") then {
        val step = Duration.ofMinutes(every.toLong * (if unit == "hour" then 60 else 1))
        val base = startAt.getOrElse(anchor)
        if !from.isBefore(base) then {
          val n = Duration.between(base, from).toMillis / step.toMillis + 1
          Some(base.plus(step.multipliedBy(n)))
        } else Some(base)
      } else {
        val anchorDate = start.map(_.toLocalDate).getOrElse(anchor.atZone(z).toLocalDate)
        val first = from.atZone(z).toLocalDate
        LazyList.iterate(first)(_.plusDays(1)).take(3700).map(d => d.atTime(time).atZone(z).toInstant -> d)
          .find((at, d) => at.isAfter(from) && matches(d, anchorDate)).map(_._1)
      }
    found.filter(at => endDate.forall(e => !at.atZone(z).toLocalDate.isAfter(e)))
  }

  /** after より後の実行を count 回分（画面の「次の 10 回」）. done はこれまでに動いた回数（maxRuns の残り）. */
  def upcoming(after: Instant, anchor: Instant, defaultZone: ZoneId, count: Int, done: Int = 0): List[Instant] = {
    val left = maxRuns.fold(count)(m => math.max(0, math.min(count, m - done)))
    Iterator.iterate(next(after, anchor, defaultZone))(_.flatMap(t => next(t, anchor, defaultZone)))
      .takeWhile(_.isDefined).map(_.get).take(left).toList
  }

  private def dow(d: LocalDate) = d.getDayOfWeek.getValue

  private def monthlyMatch(d: LocalDate): Boolean =
    if monthly == "weekday" then {
      dow(d) == weekday && {
        if nth < 0 then d.plusWeeks(1).getMonth != d.getMonth
        else (d.getDayOfMonth - 1) / 7 + 1 == nth
      }
    } else d.getDayOfMonth == math.min(dayOfMonth, d.lengthOfMonth)

  private def matches(d: LocalDate, anchor: LocalDate): Boolean = freq match {
    case "daily" => true
    case "weekly" => (if days.isEmpty then List(dow(anchor)) else days).contains(dow(d))
    case "weekdays" => dow(d) <= 5
    case "monthly" => monthlyMatch(d)
    case "custom" =>
      unit match {
        case "week" =>
          val weeks = ChronoUnit.WEEKS.between(
            anchor.`with`(TemporalAdjusters.previousOrSame(DayOfWeek.MONDAY)),
            d.`with`(TemporalAdjusters.previousOrSame(DayOfWeek.MONDAY))
          )
          weeks >= 0 && weeks % every == 0 && (if days.isEmpty then List(dow(anchor)) else days).contains(dow(d))
        case "month" =>
          val months = ChronoUnit.MONTHS.between(anchor.withDayOfMonth(1), d.withDayOfMonth(1))
          months >= 0 && months % every == 0 && monthlyMatch(d)
        case _ =>
          val n = ChronoUnit.DAYS.between(anchor, d)
          n >= 0 && n % every == 0
      }
    case _ => false
  }
}

object Schedule {

  val Freqs = Set("daily", "weekly", "weekdays", "monthly", "custom")
  val Units = Set("minute", "hour", "day", "week", "month")

  /** トリガーの JSON の schedule を読む. */
  def parse(c: ACursor): Either[String, Schedule] = {
    def str(k: String) = c.get[String](k).toOption.map(_.trim).filter(_.nonEmpty)
    def int(k: String) = c.get[Int](k).toOption
    for {
      freq <- str("freq").filter(Freqs).toRight("頻度（freq）は daily・weekly・weekdays・monthly・custom のどれかです")
      time <- str("time").flatMap(t => scala.util.Try(LocalTime.parse(t)).toOption).orElse(Option.when(freq ==
        "custom")(LocalTime.MIDNIGHT))
        .toRight("実行する時刻（time. HH:MM）を指定してください")
      zone <- str("zone") match {
        case None => Right(None)
        case Some(z) => scala.util.Try(ZoneId.of(z)).toOption.map(Some(_)).toRight(s"タイムゾーン「$z」が分かりません")
      }
      days = c.get[List[Int]]("days").toOption.getOrElse(Nil).filter(d => d >= 1 && d <= 7).distinct.sorted
      _ <- if freq == "weekly" && days.isEmpty then Left("曜日を 1 つ以上選んでください") else Right(())
      monthly = str("monthly").filter(Set("day", "weekday")).getOrElse("day")
      dayOfMonth = int("dayOfMonth").getOrElse(1)
      _ <- if dayOfMonth < 1 || dayOfMonth > 31 then Left("日付は 1〜31 で指定してください") else Right(())
      nth = int("nth").getOrElse(1)
      _ <- if !(nth == -1 || (nth >= 1 && nth <= 4)) then Left("第何週は 1〜4 か -1（最終）で指定してください") else Right(())
      weekday = int("weekday").filter(d => d >= 1 && d <= 7).getOrElse(1)
      every = int("every").getOrElse(1)
      unit = str("unit").filter(Units).getOrElse("day")
      _ <- if every < 1 || every > 1000 then Left("繰り返しの間隔は 1〜1000 で指定してください") else Right(())
      _ <- if freq == "custom" && unit == "minute" && every < 5 then Left("分ごとの間隔は 5 以上にしてください") else Right(())
      start <- str("start") match {
        case None => Right(None)
        case Some(s) => scala.util.Try(LocalDateTime.parse(s)).toOption.map(Some(_)).toRight(s"開始日時「$s」を読めません")
      }
      end <- str("endDate") match {
        case None => Right(None)
        case Some(s) => scala.util.Try(LocalDate.parse(s)).toOption.map(Some(_)).toRight(s"終了日「$s」を読めません")
      }
      maxRuns = int("maxRuns").filter(_ > 0)
    } yield Schedule(freq, time, zone, days, monthly, dayOfMonth, nth, weekday, every, unit, start, end, maxRuns)
  }

  /** 以前の形（毎日の time か intervalMinutes）をスケジュールにする. */
  def legacy(daily: Option[LocalTime], intervalMinutes: Option[Int]): Option[Schedule] =
    intervalMinutes.map(m => Schedule("custom", LocalTime.MIDNIGHT, every = m, unit = "minute"))
      .orElse(daily.map(t => Schedule("daily", t)))
}
