package skea.core

import io.circe.Json

import scala.collection.mutable

/**
 * Jira の記法（Jira の CSV の書き出しの説明・コメント）を、本文の文書（RichText の JSON）にする.
 *
 * ブロック: {code}・{noformat}（コード）、{quote}・bq.（引用）、{panel}（中身だけ）、h1.〜h6.（見出し）、
 * *・#・-（箇条書き・番号付き. 入れ子も）、||見出し||・|セル|（表）、----（区切り線）.
 * 文中: *太字*・_斜体_・{{等幅}}・[文字|URL]・[URL]・[^添付]・[~人]・!画像!・{color}（色は外して文字だけ）・\\（改行）.
 *
 * 添付ファイルの画像（!名前!）とリンク（[^名前]）は、src・href を「jira-attachment:名前」にしておき、
 * 添付を取り込んだあとで resolveAttachments で添付の URL にする（画像は段落の中に置けないので、段落の間に出す）.
 */
object JiraWiki {

  val AttachmentScheme = "jira-attachment:"

  def toDoc(text: String): Json =
    Json.obj(
      "type" -> Json.fromString("doc"),
      "content" -> Json.fromValues(nonEmpty(blocks(text.replace("\r\n", "\n"))))
    )

  /** Jira の記法らしいか（Markdown の取り込みと見分ける）. */
  def looksLikeJira(text: String): Boolean =
    """(?m)^h[1-6]\. |\{(code|noformat|quote|panel|color)[:}]|\[[^\]|\n]+\|[^\]\n]+\]|^\|\||![^!\n]+\.[A-Za-z0-9]{2,5}(\|[^!\n]*)?!""".r
      .findFirstIn(text).isDefined

  // ---------------------------------------------------------------- ブロック

  private val Fence = """(?s)\{(code|noformat)(?::([^}]*))?\}(.*?)\{\1\}""".r
  private val Quote = """(?s)\{quote\}(.*?)\{quote\}""".r
  private val Panel = """(?s)\{panel(?::[^}]*)?\}(.*?)\{panel\}""".r

  private def blocks(text: String): List[Json] = {
    val found = List(Fence, Quote, Panel).flatMap(re => re.findFirstMatchIn(text).map(re -> _))
    found.minByOption(_._2.start) match {
      case None => lineBlocks(text)
      case Some((re, m)) =>
        val here =
          if re eq Fence then {
            val lang = Option(m.group(2)).flatMap(_.split("\\|").headOption).map(_.trim)
              .filter(l => l.nonEmpty && !l.contains("="))
            val code = m.group(3).stripPrefix("\n").stripSuffix("\n")
            List(Json.obj(
              "type" -> Json.fromString("codeBlock"),
              "attrs" -> Json.obj("language" -> lang.fold(Json.Null)(Json.fromString)),
              "content" -> (if code.isEmpty then Json.arr() else Json.arr(textNode(code, Nil)))
            ))
          } else if re eq Quote then {
            val inner = nonEmpty(blocks(m.group(1)))
            if inner.isEmpty then Nil
            else List(Json.obj("type" -> Json.fromString("blockquote"), "content" -> Json.fromValues(inner)))
          } else blocks(m.group(1))
        lineBlocks(text.substring(0, m.start)) ++ here ++ blocks(text.substring(m.end))
    }
  }

  private val Heading = """^h([1-6])\.\s+(.*)$""".r
  private val Bq = """^bq\.\s+(.*)$""".r
  private val Rule = """^-{4,}\s*$""".r
  private val ListLine = """^([*#-]+)\s+(.*)$""".r

  private def isList(l: String) = ListLine.findFirstIn(l).isDefined && !Rule.matches(l)
  private def starts(l: String) =
    l.trim.isEmpty || Heading.matches(l) || Bq.matches(l) || Rule.matches(l) || l.startsWith("|") || isList(l)

  private def lineBlocks(text: String): List[Json] = {
    val out = mutable.ListBuffer.empty[Json]
    var rest = text.split("\n", -1).toList
    while rest.nonEmpty do {
      val l = rest.head
      l match {
        case _ if l.trim.isEmpty => rest = rest.tail
        case Heading(level, t) =>
          out += Json.obj(
            "type" -> Json.fromString("heading"),
            "attrs" -> Json.obj("level" -> Json.fromInt(level.toInt)),
            "content" -> Json.fromValues(inlines(t).collect { case Left(n) => n })
          )
          rest = rest.tail
        case Bq(t) =>
          out += Json.obj(
            "type" -> Json.fromString("blockquote"),
            "content" -> Json.fromValues(nonEmpty(paragraphs(List(t))))
          )
          rest = rest.tail
        case Rule() =>
          out += Json.obj("type" -> Json.fromString("horizontalRule"))
          rest = rest.tail
        case _ if l.startsWith("|") =>
          val (rows, after) = rest.span(_.startsWith("|"))
          out += table(rows)
          rest = after
        case _ if isList(l) =>
          val (items, after) = rest.span(isList)
          out ++= lists(items.collect { case ListLine(p, t) => (p, t) })
          rest = after
        case _ =>
          val (ps, after) = rest.span(x => !starts(x))
          val (lines, next) = if ps.isEmpty then (List(l), rest.tail) else (ps, after)
          out ++= paragraphs(lines)
          rest = next
      }
    }
    out.toList
  }

  /** 箇条書き（記号の並びの長さが深さ. 最後の記号が # なら番号付き）. */
  private def lists(items: List[(String, String)]): List[Json] = {
    def build(xs: List[(String, String)], depth: Int): List[Json] = {
      val out = mutable.ListBuffer.empty[Json]
      var rest = xs
      while rest.nonEmpty do {
        val kind = if rest.head._1.lift(depth).getOrElse(rest.head._1.last) == '#' then "orderedList" else "bulletList"
        val buf = mutable.ListBuffer.empty[Json]
        var sameKind = true
        while rest.nonEmpty && sameKind do {
          val (p, t) = rest.head
          val k = if p.lift(depth).getOrElse(p.last) == '#' then "orderedList" else "bulletList"
          if k != kind && p.length <= depth + 1 then sameKind = false
          else {
            val (deeper, after) = rest.tail.span(_._1.length > depth + 1)
            val body = if p.length > depth + 1 then build(rest.take(1) ++ deeper, depth + 1) else paragraphs(List(t))
            val nested = if p.length > depth + 1 then Nil else if deeper.isEmpty then Nil else build(deeper, depth + 1)
            buf += Json.obj(
              "type" -> Json.fromString("listItem"),
              "content" -> Json.fromValues(ensurePara(nonEmpty(body ++ nested)))
            )
            rest = after
          }
        }
        if buf.nonEmpty then out += Json.obj("type" -> Json.fromString(kind), "content" -> Json.fromValues(buf.toList))
      }
      out.toList
    }
    build(items, 0)
  }

  /** 表（||見出し||・|セル|. [文字|URL] の中の | では区切らない）. */
  private def table(rows: List[String]): Json = {
    def cells(row: String): List[(Boolean, String)] = {
      val out = mutable.ListBuffer.empty[(Boolean, String)]
      val cur = new StringBuilder
      var header = false
      var depth = 0
      var i = 0
      var started = false
      while i < row.length do {
        val c = row(i)
        if c == '[' || c == '{' then { depth += 1; cur += c; i += 1 }
        else if (c == ']' || c == '}') && depth > 0 then { depth -= 1; cur += c; i += 1 }
        else if c == '|' && depth == 0 then {
          if started then out += ((header, cur.toString))
          cur.clear()
          started = true
          header = row.lift(i + 1).contains('|')
          i += (if header then 2 else 1)
        } else { cur += c; i += 1 }
      }
      if cur.toString.trim.nonEmpty then out += ((header, cur.toString))
      out.toList
    }
    val parsed = rows.map(cells).filter(_.nonEmpty)
    val width = parsed.map(_.size).maxOption.getOrElse(1)
    Json.obj(
      "type" -> Json.fromString("table"),
      "content" -> Json.fromValues(parsed.map { cs =>
        Json.obj(
          "type" -> Json.fromString("tableRow"),
          "content" -> Json.fromValues((cs ++ List.fill(width - cs.size)((false, ""))).map { (h, t) =>
            Json.obj(
              "type" -> Json.fromString(if h then "tableHeader" else "tableCell"),
              "content" -> Json.fromValues(ensurePara(nonEmpty(paragraphs(List(t.trim)))))
            )
          })
        )
      })
    )
  }

  /** 行を段落にする（行の間は改行. 画像は段落の間に出す）. */
  private def paragraphs(lines: List[String]): List[Json] = {
    val out = mutable.ListBuffer.empty[Json]
    val cur = mutable.ListBuffer.empty[Json]
    def flush(): Unit = {
      while cur.lastOption.exists(isBreak) do cur.remove(cur.length - 1)
      while cur.headOption.exists(isBreak) do cur.remove(0)
      if cur.nonEmpty then
        out += Json.obj("type" -> Json.fromString("paragraph"), "content" -> Json.fromValues(cur.toList))
      cur.clear()
    }
    lines.zipWithIndex.foreach { (l, i) =>
      if i > 0 then cur += hardBreak
      inlines(l).foreach {
        case Left(n) => cur += n
        case Right(img) => flush(); out += img
      }
    }
    flush()
    out.toList
  }

  private def isBreak(n: Json) = n.hcursor.get[String]("type").contains("hardBreak")
  private val hardBreak = Json.obj("type" -> Json.fromString("hardBreak"))
  private def nonEmpty(xs: List[Json]) = xs.filterNot(_.isNull)
  private def ensurePara(xs: List[Json]) =
    // 箇条書きの項目・表のセルは段落から始める（入れ子の箇条書き・画像だけの項目もある）
    if xs.headOption.exists(_.hcursor.get[String]("type").contains("paragraph")) then xs
    else Json.obj("type" -> Json.fromString("paragraph")) :: xs

  // ---------------------------------------------------------------- 文中

  private val Inline =
    ("""\{\{(.+?)\}\}""" + // 1 等幅
      """|\[([^\]|\n]*)\|([^\]\n]+)\]""" + // 2,3 [文字|行き先]（区切りが 2 つ以上のものも. 下で分ける）
      """|\[([\^~][^\]\n]+)\]""" + // 4 [^添付]・[~人]
      """|\[((?:https?|mailto|ftp):[^\]\s]+)\]""" + // 5 [URL]
      """|!([^!\n|]+?\.[A-Za-z0-9]{2,5})(\|[^!\n]*)?!""" + // 6,7 !画像|設定!
      """|\{color(?::[^}]*)?\}""" + // 色（外す）
      """|\\\\""" + // 改行
      """|(?<![A-Za-z0-9*])\*([^*\s](?:[^*\n]*?[^*\s])?)\*(?![A-Za-z0-9*])""" + // 8 太字
      """|(?<![A-Za-z0-9_])_([^_\s](?:[^_\n]*?[^_\s])?)_(?![A-Za-z0-9_])""" + // 9 斜体
      """|((?:https?)://[^\s\]|]+)""").r // 10 地の文の URL

  private def mark(t: String, attrs: Option[Json] = None) =
    Json.obj(("type" -> Json.fromString(t)) :: attrs.map("attrs" -> _).toList*)
  private def textNode(t: String, marks: List[Json]) =
    Json.obj(("type" -> Json.fromString("text")) :: ("text" -> Json.fromString(t)) ::
      (if marks.isEmpty then Nil else List("marks" -> Json.fromValues(marks)))*)
  private def linkMark(href: String) = mark("link", Some(Json.obj("href" -> Json.fromString(href))))

  /** 文中の要素（Left: 文中の部品、Right: 画像のブロック）. */
  private def inlines(s: String, marks: List[Json] = Nil): List[Either[Json, Json]] = {
    val out = mutable.ListBuffer.empty[Either[Json, Json]]
    var pos = 0
    def plain(t: String): Unit = if t.nonEmpty then out += Left(textNode(unescape(t), marks))
    Inline.findAllMatchIn(s).foreach { m =>
      plain(s.substring(pos, m.start))
      pos = m.end
      def g(i: Int) = Option(m.group(i))
      if g(1).isDefined then out += Left(textNode(g(1).get, marks :+ mark("code")))
      else if g(3).isDefined then {
        // [文字|行き先]・[文字|行き先|smart-link]（カードの表示の指定は捨てる）・[文字に | を含む|行き先]（行き先は最後の区切り）
        val parts = (g(2).get + "|" + g(3).get).split("\\|", -1).toList.reverse
          .dropWhile(x => x.trim.matches("(?i)smart-(link|card|embed)")).reverse
        val target = parts.lastOption.getOrElse("").trim
        val label = parts.dropRight(1).mkString("|").trim
        val href =
          if target.startsWith("^") then AttachmentScheme + target.drop(1).trim
          else if target.startsWith("~") then ""
          else target
        if href.isEmpty then plain("@" + target.drop(1).stripPrefix("accountid:"))
        else out ++= inlines(if label.nonEmpty then label else target.stripPrefix("^"), marks :+ linkMark(href))
      } else if g(4).isDefined then {
        val t = g(4).get
        if t.startsWith("^") then
          out += Left(textNode(t.drop(1).trim, marks :+ linkMark(AttachmentScheme + t.drop(1).trim)))
        else plain("@" + t.drop(1).stripPrefix("accountid:"))
      } else if g(5).isDefined then out += Left(textNode(g(5).get, marks :+ linkMark(g(5).get)))
      else if g(6).isDefined then {
        val name = g(6).get.trim
        val width = g(7).flatMap(o => """width=(\d+)""".r.findFirstMatchIn(o).map(_.group(1).toInt))
        val src = if name.matches("(?i)^https?://.*") then name else AttachmentScheme + name
        out += Right(Json.obj(
          "type" -> Json.fromString("image"),
          "attrs" -> Json.obj(
            "src" -> Json.fromString(src),
            "alt" -> Json.fromString(name.split('/').last),
            "width" -> width.fold(Json.Null)(Json.fromInt)
          )
        ))
      } else if g(8).isDefined then out ++= inlines(g(8).get, marks :+ mark("bold"))
      else if g(9).isDefined then out ++= inlines(g(9).get, marks :+ mark("italic"))
      else if g(10).isDefined then {
        // リンクの文字の中の URL は、もう一度リンクにしない
        if marks.exists(_.hcursor.get[String]("type").contains("link")) then plain(g(10).get)
        else out += Left(textNode(g(10).get, marks :+ linkMark(g(10).get)))
      } else if m.matched == "\\\\" then out += Left(hardBreak)
      // {color} は外すだけ
    }
    plain(s.substring(pos))
    out.toList
  }

  private def unescape(t: String) = t.replaceAll("""\\([*_\-+{}\[\]!|#~^])""", "$1")

  // ---------------------------------------------------------------- 添付の差し替え

  /**
   * 「jira-attachment:名前」の画像・リンクを、添付の URL（名前 → URL）にする. 見つからない画像は「📎 名前」の文字に、
   * 見つからないリンクはリンクを外す. 書き換えたら Some.
   */
  def resolveAttachments(doc: Json, urls: Map[String, String]): Option[Json] = {
    var changed = false
    def url(src: String) = urls.get(src.stripPrefix(AttachmentScheme).trim)
    def go(n: Json): List[Json] = {
      val c = n.hcursor
      val tpe = c.get[String]("type").getOrElse("")
      val src = c.downField("attrs").get[String]("src").toOption
      if tpe == "image" && src.exists(_.startsWith(AttachmentScheme)) then {
        changed = true
        url(src.get) match {
          case Some(u) => List(n.hcursor.downField("attrs").downField("src").set(Json.fromString(u)).top.get)
          case None =>
            val p = Json.obj(
              "type" -> Json.fromString("paragraph"),
              "content" -> Json.arr(textNode("📎 " + src.get.stripPrefix(AttachmentScheme), Nil))
            )
            List(p)
        }
      } else {
        val withMarks = c.downField("marks").focus.flatMap(_.asArray) match {
          case Some(ms)
              if ms.exists(m =>
                m.hcursor.downField("attrs").get[String]("href").exists(_.startsWith(AttachmentScheme))
              ) =>
            changed = true
            val fixed = ms.flatMap { m =>
              m.hcursor.downField("attrs").get[String]("href").toOption.filter(_.startsWith(AttachmentScheme)) match {
                case Some(h) =>
                  url(h).map(u => m.hcursor.downField("attrs").downField("href").set(Json.fromString(u)).top.get)
                case None => Some(m)
              }
            }
            n.mapObject(o => if fixed.isEmpty then o.remove("marks") else o.add("marks", Json.fromValues(fixed)))
          case _ => n
        }
        withMarks.hcursor.downField("content").focus.flatMap(_.asArray) match {
          case Some(kids) => List(withMarks.mapObject(_.add("content", Json.fromValues(kids.toList.flatMap(go)))))
          case None => List(withMarks)
        }
      }
    }
    val out = go(doc).headOption.getOrElse(doc)
    Option.when(changed)(out)
  }
}
