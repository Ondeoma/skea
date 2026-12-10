package skea.api

import cats.effect.*
import skea.core.*
import sbirds.shared.AppError

import java.time.{LocalDate, ZoneId}
import java.util.UUID

/** 処理の結果（失敗は AppError: エラーコードと文言）. */
type Res[A] = IO[Either[AppError, A]]

/** 操作する人と、自動化の連鎖の深さ（ルールが別のルールを起動する深さ）。 */
final case class Op(s: AuthSession, depth: Int = 0) {
  def userId: UUID = s.user.id
  def via: String = s.viaString
  def today: LocalDate = LocalDate.now(Op.zone(s.user.timezone))
}

object Op {
  def zone(tz: String): ZoneId = scala.util.Try(ZoneId.of(tz)).getOrElse(ZoneId.of("Asia/Tokyo"))
}

/** 受け取ったファイル（一時ファイル）。 */
final case class Upload(name: String, contentType: String, path: fs2.io.file.Path, size: Long)

/** 日付の入力（yyyy-MM-dd）。 */
object Dates {
  def parse(s: Option[String], what: String): Either[AppError, Option[LocalDate]] =
    s.map(_.trim).filter(_.nonEmpty) match {
      case None => Right(None)
      case Some(v) =>
        scala.util.Try(LocalDate.parse(v)).toOption.toRight(AppError(
          ErrorCode.DateFormatInvalid,
          s"$what は yyyy-MM-dd で指定してください"
        )).map(Some(_))
    }
}
