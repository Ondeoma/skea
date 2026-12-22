package skea.web

import org.scalajs.dom

/**
 * 画面の絞り込みを URL のクエリに持たせる（リロード・ブックマーク・共有で同じ状態に戻すため）.
 * 書き換えは replaceState（履歴を増やさない）. 空の値は書かない.
 */
object UrlState {

  private def params = new dom.URLSearchParams(dom.window.location.search)

  /** クエリの値（無ければ None. 空の値は Some("")）. */
  def get(name: String): Option[String] = Option(params.get(name))

  def getOr(name: String, default: String): String = get(name).getOrElse(default)

  /** 今のパスのクエリを、指定の値で置き換える（ハッシュは残す）. keepEmpty の名前は空でも書く. */
  def set(values: List[(String, String)], keepEmpty: Set[String] = Set.empty): Unit = {
    val p = new dom.URLSearchParams()
    values.foreach { case (k, v) => if (v.nonEmpty || keepEmpty(k)) p.append(k, v) }
    val qs = p.toString
    val loc = dom.window.location
    val next = loc.pathname + (if (qs.isEmpty) "" else "?" + qs) + loc.hash
    if (next != loc.pathname + loc.search + loc.hash)
      dom.window.history.replaceState(dom.window.history.state, "", next)
  }
}
