package skea.shared

/** 文章の中のタスクID（SKEA-123）の見つけ方（コミットのリンクと、画面の本文のリンクで同じ規則にする）. */
object TaskKeyText {

  // 前の文字は find で確かめる（後読みの正規表現は、古い Safari で使えない）
  private val KeyRe = """[A-Z][A-Z0-9]{1,9}-[1-9][0-9]{0,9}(?![A-Za-z0-9_])""".r
  private val PathRe = """^/(?:p/[^/]+/)?tasks/([A-Za-z][A-Za-z0-9]{1,9}-[1-9][0-9]{0,9})/?$""".r

  private def joins(c: Char): Boolean =
    (c >= 'A' && c <= 'Z') ||
      (c >= 'a' && c <= 'z') ||
      (c >= '0' && c <= '9') || c == '_' || c == '-'

  /** 出てきた順の（始まりの位置, タスクID）. 前後が英数字・_（前は - も）につながっているものは除く. */
  def find(text: String): List[(Int, String)] =
    KeyRe.findAllMatchIn(text).filter(m => m.start == 0 || !joins(text.charAt(m.start - 1)))
      .map(m => m.start -> m.matched).toList

  /** タスクの画面の URL のパス（/tasks/SKEA-12）のタスクID. */
  def ofPath(path: String): Option[String] = path match {
    case PathRe(k) => Some(k.toUpperCase)
    case _ => None
  }

}
