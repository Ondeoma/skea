package skea.db

import scala.util.Try

/** カスタムフィールドの値の確認（種類が URL・日時のもの）。 */
object FieldValues {

  /** http / https で、ホストがある URL（2000 文字まで）。 */
  def url(s: String): Boolean =
    s.length <= 2000 && Try(java.net.URI(s)).toOption.exists(u =>
      Option(u.getScheme).exists(x => x.equalsIgnoreCase("http") || x.equalsIgnoreCase("https")) &&
        Option(u.getHost).exists(_.nonEmpty)
    )

  /** タイムゾーン付きの ISO 8601 の日時（例 2026-12-11T14:30:00+09:00・2026-12-11T05:30:00Z）。 */
  def dateTime(s: String): Boolean = Try(java.time.OffsetDateTime.parse(s)).isSuccess
}
