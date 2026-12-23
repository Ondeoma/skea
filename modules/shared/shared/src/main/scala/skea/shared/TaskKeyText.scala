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

  /**
   * 入力中の本文で、打ち終わったと分かるタスクID（始まりの位置, タスクID）. 後ろが区切り（半角・全角の空白、句読点・閉じ括弧、日本語の文字など）か、
   * 行の終わりのもの. ブランチ名・パスなどの途中かもしれないもの（前が /、後ろが - / . など）は除く.
   */
  def typed(text: String): List[(Int, String)] =
    find(text).filter { (at, key) =>
      val end = at + key.length
      (at == 0 || text.charAt(at - 1) != '/') && (end == text.length || closes(text.charAt(end)))
    }

  private def closes(c: Char): Boolean = c > 127 || c.isWhitespace || ",;!?)]}\"'".indexOf(c.toInt) >= 0

  /** タスクの画面の URL のパス（/tasks/SKEA-12）のタスクID. */
  def ofPath(path: String): Option[String] = path match {
    case PathRe(k) => Some(k.toUpperCase)
    case _ => None
  }

}
