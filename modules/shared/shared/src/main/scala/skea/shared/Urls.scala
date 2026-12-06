package skea.shared

/** 外部の URL の確かめ方（画面のリンク・連携の設定で共通）。 */
object Urls {

  /** http・https の URL なら、前後の空白を除いたもの。 */
  def http(u: String): Option[String] = {
    val t = u.trim
    val l = t.toLowerCase
    Option.when(l.startsWith("https://") || l.startsWith("http://"))(t)
  }

  def isHttp(u: String): Boolean = http(u).isDefined
}
