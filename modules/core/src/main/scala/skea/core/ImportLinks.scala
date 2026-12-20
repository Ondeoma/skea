package skea.core

import io.circe.Json

/**
 * 取り込んだ説明の中の、元の課題（Jira の ABC-12 など）へのリンクを、取り込んだ先のタスクへのリンクに差し替える.
 *
 * 対象は、課題の URL（…/browse/ABC-12、…/issues/ABC-12、?selectedIssue=ABC-12）・Jira の記法の [文字|URL]・[ABC-12]・
 * 文中の課題キー（Jira は ABC-12 を課題へのリンクにする）・リンクのマーク（[文字](URL)）。
 * 差し替えた先は、タスクのキーを文字にした /tasks/<キー> へのリンク。表にない課題へのリンクと、コード・ほかの URL へのリンクの中、
 * 見つからなかった添付の「📎 名前」はそのまま残す.
 */
object ImportLinks {

  private val Key = """[A-Z][A-Z0-9_]*-[1-9][0-9]*"""
  private val KeyOnly = s"^($Key)$$".r
  private val UrlKey = s"""(?:/browse/|/issues/|[?&]selectedIssue=)($Key)(?![A-Za-z0-9_\\-])""".r

  /** [文字|対象]・[文字|対象|smart-link]・[対象]・URL・課題キー（この順で探す）. */
  private val Token = (
    """\[([^\[\]|\n]*)\|([^\[\]|\n]+)(?:\|[^\[\]\n]*)?\]""" + // 1: 文字, 2: 対象
      s"""|\\[(https?://[^\\[\\]|\\s]+|$Key)\\]""" + // 3: 対象
      """|(https?://[^\s\[\]|<>"]+)""" + // 4: URL
      s"""|(?<![A-Za-z0-9_\\-/.])($Key)(?![A-Za-z0-9_])""" // 5: 課題キー
  ).r

  /** 課題キーか、課題の URL から、元の課題キーを取り出す. */
  def keyOf(target: String): Option[String] = {
    val t = target.trim
    t match {
      case KeyOnly(k) => Some(k)
      case _ if t.startsWith("http://") || t.startsWith("https://") => UrlKey.findFirstMatchIn(t).map(_.group(1))
      case _ => None
    }
  }

  /** 文書の中にある、元の課題キーの候補（表を引く前に、どのキーが要るかを知るため）. */
  def keysIn(doc: Json): Set[String] = {
    val b = Set.newBuilder[String]
    walkText(doc, inCode = false) { (n, inCode) =>
      if !inCode then {
        linkHref(n).flatMap(keyOf).foreach(b += _)
        Token.findAllMatchIn(text(n)).foreach { m =>
          Option(m.group(2)).orElse(Option(m.group(3))).orElse(Option(m.group(4))).flatMap(keyOf).foreach(b += _)
          Option(m.group(5)).foreach(b += _)
        }
      }
    }
    b.result()
  }

  /** 差し替えた文書. 何も変わらなければ None. keys は元の課題キー → タスクのキー. */
  def rewrite(doc: Json, keys: Map[String, String]): Option[Json] =
    if keys.isEmpty then None
    else {
      val out = node(doc, keys, inCode = false)
      Option.when(out != doc)(out)
    }

  // ------------------------------------------------------------------ 内部

  private def tpe(n: Json): String = n.hcursor.get[String]("type").getOrElse("")
  private def text(n: Json): String = n.hcursor.get[String]("text").getOrElse("")
  private def marks(n: Json): List[Json] = n.hcursor.downField("marks").focus.flatMap(_.asArray).map(_.toList)
    .getOrElse(Nil)
  private def isCode(n: Json): Boolean = marks(n).exists(m => tpe(m) == "code")
  private def linkHref(n: Json): Option[String] =
    marks(n).find(m => tpe(m) == "link").flatMap(_.hcursor.downField("attrs").get[String]("href").toOption)

  private def walkText(n: Json, inCode: Boolean)(f: (Json, Boolean) => Unit): Unit =
    if tpe(n) == "text" then f(n, inCode || isCode(n))
    else
      n.hcursor.downField("content").focus.flatMap(_.asArray).foreach(_.foreach(c =>
        walkText(c, inCode || tpe(n) == "codeBlock")(f)
      ))

  private def linkMark(key: String): Json =
    Json.obj("type" -> Json.fromString("link"), "attrs" -> Json.obj("href" -> Json.fromString(s"/tasks/$key")))

  /** タスクへのリンクにした文字（ほかのマークは残す）. */
  private def linked(label: String, key: String, base: List[Json]): Json =
    Json.obj(
      "type" -> Json.fromString("text"),
      "text" -> Json.fromString(label),
      "marks" -> Json.fromValues(base.filterNot(m => tpe(m) == "link") :+ linkMark(key))
    )

  private def plain(t: String, base: List[Json]): Json =
    Json.obj(
      ("type" -> Json.fromString("text")) :: ("text" -> Json.fromString(t)) ::
        (if base.isEmpty then Nil else List("marks" -> Json.fromValues(base)))*
    )

  private def node(n: Json, keys: Map[String, String], inCode: Boolean): Json = {
    val code = inCode || tpe(n) == "codeBlock"
    n.hcursor.downField("content").focus.flatMap(_.asArray) match {
      case Some(cs) =>
        val next = cs.flatMap(c => if tpe(c) == "text" then textNode(c, keys, code) else List(node(c, keys, code)))
        n.mapObject(_.add("content", Json.fromValues(next)))
      case None => n
    }
  }

  /** 1 つの文字のノードを、差し替えた文字のノードの並びにする. */
  private def textNode(n: Json, keys: Map[String, String], inCode: Boolean): List[Json] =
    // 添付の名前（見つからなかった添付の「📎 名前」）の中の課題キーは、差し替えない（添付を埋め込めなくなる）
    if inCode || isCode(n) || text(n).startsWith(JiraWiki.Clip) then List(n)
    else {
      val t = text(n)
      val ms = marks(n)
      linkHref(n) match {
        case Some(href) =>
          // リンクの中の文字は分けない（ほかの URL へのリンクを壊さない）
          keyOf(href).flatMap(k => keys.get(k).map(k -> _)) match {
            case Some((old, to)) =>
              val label = if t.trim == href.trim || t.trim == old then to else t
              List(linked(label, to, ms))
            case None => List(n)
          }
        case None =>
          val out = List.newBuilder[Json]
          var pos = 0
          var changed = false
          Token.findAllMatchIn(t).foreach { m =>
            val (target, label, url) =
              if m.group(2) != null then (m.group(2), Some(m.group(1).trim).filter(_.nonEmpty), false)
              else if m.group(3) != null then (m.group(3), None, false)
              else if m.group(4) != null then (m.group(4), None, true)
              else (m.group(5), None, false)
            // URL の後ろの句読点・閉じ括弧は URL に含めない
            val (core, tail) =
              if url then {
                val c = target.reverse.dropWhile(ch => ".,;:!?)）」』".contains(ch)).reverse
                (c, target.drop(c.length))
              } else (target, "")
            keyOf(core).flatMap(k => keys.get(k).map(k -> _)) match {
              case Some((old, to)) =>
                if m.start > pos then out += plain(t.substring(pos, m.start), ms)
                val shown = label.filterNot(l => l == old || l == core.trim || l == to).getOrElse(to)
                out += linked(shown, to, ms)
                if tail.nonEmpty then out += plain(tail, ms)
                pos = m.end
                changed = true
              case None => ()
            }
          }
          if !changed then List(n)
          else {
            if pos < t.length then out += plain(t.substring(pos), ms)
            out.result()
          }
      }
    }
}
