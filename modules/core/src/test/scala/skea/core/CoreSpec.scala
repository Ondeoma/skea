package skea.core

import sbirds.shared.FractionalIndex
import io.circe.Json
import io.circe.parser.parse

import skea.shared.{Minutes, ScmKeys, TaskKeyText}

import java.time.LocalDate
import java.util.UUID

class CoreSpec extends munit.FunSuite {

  test("TaskKeys: コミットメッセージからタスクIDを取り出す") {
    assertEquals(
      TaskKeys.extract("SKEA-12 ログインを直す (fix SKEA-3, OTHER-1) xSKEA-9 SKEA-0"),
      List("SKEA-12", "SKEA-3", "OTHER-1")
    )
    assertEquals(TaskKeys.extract("feature/SKEA-7 x-SKEA-8 SKEA-9a SKEA_1-2 （SKEA-10）を"), List("SKEA-7", "SKEA-10"))
    assertEquals(TaskKeys.parse("skea-15"), Some(("SKEA", 15L)))
    assertEquals(TaskKeys.parse("SKEA"), None)
  }

  test("ScmKeys: 区切りと大文字・末尾の - をそろえ、キーの形でないものは断る") {
    def clean(s: String) = ScmKeys.clean(ScmKeys(ScmKeys.split(s))).map(_.keys)
    assertEquals(clean("new, old-\u3000NEW、A1"), Some(List("A1", "NEW", "OLD")))
    assertEquals(clean(" "), Some(Nil))
    List("NEW-1", "N", "1A", "ABCDEFGHIJK", "日本").foreach(k => assertEquals(clean(k), None, k))
  }

  test("TaskKeyText: 本文の中の位置と、タスクの URL のパス") {
    assertEquals(
      TaskKeyText.find("前 SKEA-12、DEMO-20 と SKEA-12"),
      List(2 -> "SKEA-12", 10 -> "DEMO-20", 20 -> "SKEA-12")
    )
    // 入力中: 半角・全角のスペース、句読点、行の終わりで区切る. 続きがあるかもしれないものは待つ
    List("DEMO-20 ", "DEMO-20\u3000コメント", "DEMO-20、", "DEMO-20の件", "DEMO-20\u00a0", "DEMO-20").foreach(t =>
      assertEquals(TaskKeyText.typed(t), List(0 -> "DEMO-20"), t)
    )
    List("DEMO-20-fix ", "DEMO-20a", "feature/DEMO-20 ", "DEMO-20.txt", "DEMO- ").foreach(t =>
      assertEquals(TaskKeyText.typed(t), Nil, t)
    )
    assertEquals(TaskKeyText.ofPath("/tasks/demo-20"), Some("DEMO-20"))
    assertEquals(TaskKeyText.ofPath("/p/DEMO/tasks/DEMO-20/"), Some("DEMO-20"))
    assertEquals(TaskKeyText.ofPath("/api/tasks/DEMO-20"), None)
    assertEquals(TaskKeyText.ofPath("/tasks/DEMO-20/history"), None)
  }

  test("RichText: 本文に置いたタスクへのリンク（taskMention）") {
    def doc(key: String) = parse(
      s"""{"type":"doc","content":[{"type":"paragraph","content":[{"type":"taskMention","attrs":{"key":"$key"}},{"type":"text","text":" と同じ"}]}]}"""
    ).toOption.get
    assertEquals(
      RichText.toHtml(doc("DEMO-20")),
      """<p><a class="task-ref" href="/tasks/DEMO-20">DEMO-20</a> と同じ</p>"""
    )
    assertEquals(RichText.toPlain(doc("DEMO-20")), "DEMO-20 と同じ")
    assertEquals(RichText.toHtml(doc("<b>")), "<p> と同じ</p>")
  }

  test("Minutes: 入力と表示") {
    assertEquals(Minutes.parse("1h 30m"), Some(90))
    assertEquals(Minutes.parse("1.5h"), Some(90))
    assertEquals(Minutes.parse("45"), Some(45))
    assertEquals(Minutes.parse("2時間"), Some(120))
    assertEquals(Minutes.parse("abc"), None)
    assertEquals(Minutes.format(90), "1h 30m")
  }

  test("FractionalIndex: 前後の間に入る") {
    val a = FractionalIndex.after(None)
    val b = FractionalIndex.after(Some(a))
    val m = FractionalIndex.between(Some(a), Some(b))
    assert(a < m && m < b, s"$a < $m < $b")
    val first = FractionalIndex.between(None, Some(a))
    assert(first < a)
    // 逆順・同じ値でも例外にしない（後ろに置く）
    assert(FractionalIndex.between(Some(b), Some(a)) > b)
  }

  test("SearchQuery: 絞り込み構文") {
    val q = SearchQuery.parse(
      """project:SKEA status:進行中 -label:保留 due<2026-12-01 "ログイン 画面" バグ -除外 order:-updated,key"""
    ).toOption.get
    assertEquals(
      q.filters.map(f => (f.key, f.op, f.value, f.negate)),
      List(
        ("project", SearchQuery.Op.Eq, "SKEA", false),
        ("status", SearchQuery.Op.Eq, "進行中", false),
        ("label", SearchQuery.Op.Eq, "保留", true),
        ("due", SearchQuery.Op.Lt, "2026-12-01", false)
      )
    )
    assertEquals(q.text, List("ログイン 画面", "バグ"))
    assertEquals(q.negText, List("除外"))
    assertEquals(q.order, List("updated" -> false, "key" -> true))
    assert(SearchQuery.parse("order:foo").isLeft)
    val today = LocalDate.of(2026, 11, 15)
    assertEquals(SearchQuery.date("-7d", today), Some(LocalDate.of(2026, 11, 8)))
    assertEquals(SearchQuery.date("today", today), Some(today))
    assertEquals(SearchQuery.phrase("a\"b"), "\"a\\\"b\"")
  }

  test("RichText: 許可した要素だけを HTML にする") {
    val id = UUID.randomUUID()
    val doc = parse(s"""{"type":"doc","content":[
      {"type":"paragraph","content":[{"type":"text","text":"<b>x</b>","marks":[{"type":"bold"}]},
        {"type":"text","text":"link","marks":[{"type":"link","attrs":{"href":"javascript:alert(1)"}}]},
        {"type":"mention","attrs":{"id":"$id","label":"山田"}}]},
      {"type":"script","content":[{"type":"text","text":"y"}]},
      {"type":"image","attrs":{"src":"javascript:x"}}
    ]}""").toOption.get
    val html = RichText.toHtml(doc)
    assertEquals(
      html,
      s"""<p><strong>&lt;b&gt;x&lt;/b&gt;</strong>link<span class="mention" data-user-id="$id">@山田</span></p>y"""
    )
    assertEquals(RichText.mentions(doc), Set(id))
    assertEquals(RichText.toPlain(doc), "<b>x</b>link@山田\ny")
  }

  test("RichText: 画像の幅・寄せ方向と、セルの色（許可した値だけ）") {
    val doc = parse("""{"type":"doc","content":[
      {"type":"image","attrs":{"src":"/api/attachments/x","alt":"a","width":320.4,"align":"center"}},
      {"type":"image","attrs":{"src":"/api/attachments/y","width":"100%","align":"evil\" onload=\"x"}},
      {"type":"table","content":[{"type":"tableRow","content":[
        {"type":"tableCell","attrs":{"backgroundColor":"yellow"},"content":[{"type":"paragraph"}]},
        {"type":"tableCell","attrs":{"backgroundColor":"url(x)"},"content":[{"type":"paragraph"}]}]}]}
    ]}""").toOption.get
    assertEquals(
      RichText.toHtml(doc),
      """<img src="/api/attachments/x" alt="a" width="320" data-align="center" loading="lazy"><img src="/api/attachments/y" alt="" loading="lazy">""" +
        """<table><tbody><tr><td data-bg="yellow"><p></p></td><td><p></p></td></tr></tbody></table>"""
    )
  }

  test("RichText: グループ・役割へのメンション") {
    val g = UUID.randomUUID()
    val doc = parse(s"""{"type":"doc","content":[{"type":"paragraph","content":[
      {"type":"mention","attrs":{"id":"g:$g","label":"開発"}},{"type":"mention","attrs":{"id":"r:all","label":"全員"}},
      {"type":"mention","attrs":{"id":"r:evil","label":"x"}}]}]}""").toOption.get
    assertEquals(RichText.groupMentions(doc), Set(s"g:$g", "r:all"))
    assertEquals(RichText.mentions(doc), Set.empty[UUID])
    assert(RichText.toHtml(doc).contains(s"""<span class="mention group" data-group="g:$g">@開発</span>"""))
  }

  test("Recurrence: 毎日・毎週・毎月（月末に丸める）") {
    import skea.shared.Frequency
    val d = LocalDate.of(2026, 11, 15) // 日曜
    assertEquals(Recurrence.next(Frequency.Daily, None, None, d), LocalDate.of(2026, 11, 16))
    assertEquals(Recurrence.next(Frequency.Weekly, Some(1), None, d), LocalDate.of(2026, 11, 16))
    assertEquals(Recurrence.next(Frequency.Weekly, Some(7), None, d), LocalDate.of(2026, 11, 22))
    assertEquals(Recurrence.next(Frequency.Monthly, None, Some(20), d), LocalDate.of(2026, 11, 20))
    assertEquals(Recurrence.next(Frequency.Monthly, None, Some(15), d), LocalDate.of(2026, 12, 15))
    assertEquals(
      Recurrence.next(Frequency.Monthly, None, Some(31), LocalDate.of(2027, 1, 31)),
      LocalDate.of(2027, 2, 28)
    )
  }

  test("RichText: 地の文の URL をリンクにする") {
    def a(u: String) = s"""<a href="$u" target="_blank" rel="noopener noreferrer nofollow">$u</a>"""
    def html(t: String) = RichText.toHtml(RichText.fromPlain(t))
    val bb = "https://bitbucket.org/octava/scala-insatu-bu/src/main/A.scala#lines-95"
    assertEquals(html(s"該当箇所は${bb}、修正してください。"), s"<p>該当箇所は${a(bb)}、修正してください。</p>")
    // 全角の括弧・文末の句点・半角の点は含めない. URL の中の対になった括弧は残す
    val gh = "https://github.com/Ondeoma/skea/blob/main/x.scala"
    assertEquals(html(s"（${gh}）"), s"<p>（${a(gh)}）</p>")
    assertEquals(html(s"see ${gh}."), s"<p>see ${a(gh)}.</p>")
    val wiki = "https://en.wikipedia.org/wiki/Foo_(bar)"
    assertEquals(html(s"(${wiki})"), s"<p>(${a(wiki)})</p>")
    // http・https 以外はリンクにしない. 中身はエスケープする
    assertEquals(html("javascript:alert(1) ftp://x"), "<p>javascript:alert(1) ftp://x</p>")
    assertEquals(
      html("https://a.example/?q=<script>"),
      s"<p>${a("https://a.example/?q=")}&lt;script&gt;</p>"
    )
    // リンクの記法・コードの中はそのまま
    assertEquals(
      RichText.toHtml(RichText.fromMarkdown("[リンク](https://example.com) と `https://example.com/x`")),
      """<p><a href="https://example.com" target="_blank" rel="noopener noreferrer nofollow">リンク</a> と <code>https://example.com/x</code></p>"""
    )
  }

  test("RichText: Markdown に戻す（MCP の get_task）") {
    val md =
      "## 見出し\n\n本文 **太字** と `コード` と [リンク](https://example.com)\n\n> 引用\n\n- a\n- b\n\n1. x\n2. y\n\n- [x] 済み\n- [ ] まだ\n\n```scala\nval a = 1\n```"
    assertEquals(RichText.toMarkdown(RichText.fromMarkdown(md)), md)
  }

  test("RichText: Markdown 風の入力") {
    val doc = RichText.fromMarkdown("# 見出し\n\n- a\n- **b**\n\n本文 [リンク](https://example.com)")
    assertEquals(
      RichText.toHtml(doc),
      """<h1>見出し</h1><ul><li><p>a</p></li><li><p><strong>b</strong></p></li></ul><p>本文 <a href="https://example.com" target="_blank" rel="noopener noreferrer nofollow">リンク</a></p>"""
    )
    assert(RichText.isBlank(RichText.fromPlain("  ")))
    // 表（行末に「  」が付いていても）は表として描く
    assertEquals(
      RichText.toHtml(RichText.fromMarkdown("| 画面 | 修正前 |  \n|---|---|  \n| 一覧 | `x` |")),
      "<table><tbody><tr><th><p>画面</p></th><th><p>修正前</p></th></tr><tr><td><p>一覧</p></td><td><p><code>x</code></p></td></tr></tbody></table>"
    )
    // 見出しの形でない「#」で始まる行で止まらない
    assertEquals(
      RichText.toHtml(RichText.fromMarkdown("#123 の続き\n#!/bin/sh\n####### 7つ\n本文")),
      "<p>#123 の続き<br>#!/bin/sh<br>####### 7つ<br>本文</p>"
    )
  }

  test("JiraWiki: Jira の記法を本文にする") {
    def html(s: String) = RichText.toHtml(JiraWiki.toDoc(s))
    assertEquals(
      html("h2. 手順\n*太字* と _斜体_ と {{ls -l}}"),
      "<h2>手順</h2><p><strong>太字</strong> と <em>斜体</em> と <code>ls -l</code></p>"
    )
    // コード・整形済みは中身をそのまま（中の記号も解釈しない）
    assertEquals(
      html("{code:java}\nval *a* = 1\n{code}"),
      """<pre><code class="language-java">val *a* = 1</code></pre>"""
    )
    assertEquals(html("前\n{noformat}\n|a|b|\n{noformat}\n後"), "<p>前</p><pre><code>|a|b|</code></pre><p>後</p>")
    assertEquals(html("{quote}\n引用 1\n引用 2\n{quote}"), "<blockquote><p>引用 1<br>引用 2</p></blockquote>")
    assertEquals(html("bq. ひとこと"), "<blockquote><p>ひとこと</p></blockquote>")
    // 入れ子の箇条書き・番号付き
    assertEquals(
      html("* 一\n** 一の一\n* 二\n# 手順1\n# 手順2"),
      "<ul><li><p>一</p><ul><li><p>一の一</p></li></ul></li><li><p>二</p></li></ul><ol><li><p>手順1</p></li><li><p>手順2</p></li></ol>"
    )
    // 表（リンクの中の | では区切らない）
    assertEquals(
      html("||名前||URL||\n|社内|[Wiki|https://wiki.example.com]|"),
      """<table><tbody><tr><th><p>名前</p></th><th><p>URL</p></th></tr><tr><td><p>社内</p></td><td><p><a href="https://wiki.example.com" target="_blank" rel="noopener noreferrer nofollow">Wiki</a></p></td></tr></tbody></table>"""
    )
    assertEquals(html("上\n----\n下"), "<p>上</p><hr><p>下</p>")
    // 色は外して文字だけ、行の途中の \\ は改行、[~人] は @ の文字
    assertEquals(html("{color:#ff0000}赤い{color}文字\\\\次の行 [~accountid:5b1a]"), "<p>赤い文字<br>次の行 @5b1a</p>")
    // 区切りが 2 つ: カードの表示の指定は捨てる. 文字に | を含むものは、最後の区切りの後が行き先
    assertEquals(
      html(
        "[https://x.example.com/a|https://x.example.com/a|smart-link] と [Re: A-7: 決算 | Comment|https://x.atlassian.net/browse/A-7?focusedCommentId=1]"
      ),
      """<p><a href="https://x.example.com/a" target="_blank" rel="noopener noreferrer nofollow">https://x.example.com/a</a> と """ +
        """<a href="https://x.atlassian.net/browse/A-7?focusedCommentId=1" target="_blank" rel="noopener noreferrer nofollow">Re: A-7: 決算 | Comment</a></p>"""
    )
    // 「!」だけ・拡張子のないものは画像にしない
    assertEquals(html("見ました! ありがとう!"), "<p>見ました! ありがとう!</p>")
  }

  test("JiraWiki: 添付の画像・リンクを、取り込んだ添付の URL にする") {
    val doc = JiraWiki.toDoc("画面は\n!スクリーンショット 1.png|thumbnail!\nです。資料は [^仕様.pdf]、[こちら|^手順.docx]、!無い.png!")
    val files = Map(
      "スクリーンショット 1.png" -> JiraWiki.Embed("/api/attachments/a1", image = true),
      "仕様.pdf" -> JiraWiki.Embed("/api/attachments/a2", image = false)
    )
    val (out, n) = JiraWiki.resolveAttachments(doc, files.get).get
    assertEquals(n, 2)
    assertEquals(
      RichText.toHtml(out),
      """<p>画面は</p><img src="/api/attachments/a1" alt="スクリーンショット 1.png" loading="lazy"><p>です。資料は """ +
        """<a href="/api/attachments/a2" target="_blank" rel="noopener noreferrer nofollow">仕様.pdf</a>、こちら、</p><p>📎 無い.png</p>"""
    )
    // 添付の印がなければ書き換えない
    assertEquals(JiraWiki.resolveAttachments(JiraWiki.toDoc("ただの文"), files.get), None)
    // 見つからなかったもの（「📎 無い.png」・[こちら|^手順.docx]）は、あとで添付を付けたときに埋め込む
    assertEquals(JiraWiki.resolveAttachments(out, files.get), None)
    val later = files ++ Map(
      "無い.png" -> JiraWiki.Embed("/api/attachments/a3", image = true),
      "手順.docx" -> JiraWiki.Embed("/api/attachments/a4", image = false)
    )
    val (again, n2) = JiraWiki.resolveAttachments(out, later.get).get
    assertEquals(n2, 2)
    assertEquals(
      RichText.toHtml(again),
      """<p>画面は</p><img src="/api/attachments/a1" alt="スクリーンショット 1.png" loading="lazy"><p>です。資料は """ +
        """<a href="/api/attachments/a2" target="_blank" rel="noopener noreferrer nofollow">仕様.pdf</a>、""" +
        """<a href="/api/attachments/a4" target="_blank" rel="noopener noreferrer nofollow">こちら</a>、</p>""" +
        """<img src="/api/attachments/a3" alt="無い.png" loading="lazy">"""
    )
    // 2 回目は何もしない
    assertEquals(JiraWiki.resolveAttachments(again, later.get), None)
    // 画像でない添付を !名前! で埋め込んだものは、ファイルへのリンクにする
    val (pdf, _) =
      JiraWiki.resolveAttachments(JiraWiki.toDoc("!仕様.pdf!"), files.get).get
    assertEquals(
      RichText.toHtml(pdf),
      """<p><a href="/api/attachments/a2" target="_blank" rel="noopener noreferrer nofollow">📎 仕様.pdf</a></p>"""
    )
  }

  test("JiraWiki: 前の取り込みで文字にした「📎 名前」と添付の名前を、添付の埋め込みにする") {
    def para(nodes: Json*) = Json.obj("type" -> Json.fromString("paragraph"), "content" -> Json.fromValues(nodes))
    def text(t: String) = Json.obj("type" -> Json.fromString("text"), "text" -> Json.fromString(t))
    def doc(blocks: Json*) = Json.obj("type" -> Json.fromString("doc"), "content" -> Json.fromValues(blocks))
    val item = Json.obj(
      "type" -> Json.fromString("bulletList"),
      "content" ->
        Json.arr(Json.obj("type" -> Json.fromString("listItem"), "content" -> Json.arr(para(text("📎 図.png")))))
    )
    val code = Json.obj("type" -> Json.fromString("codeBlock"), "content" -> Json.arr(text("仕様.pdf")))
    val old = doc(
      para(text("📎 image-1.png")),
      para(text("資料は "), text("仕様.pdf"), text(" です")),
      para(text("仕様.pdf を見る")),
      item,
      code,
      para(text("📎 知らない.png"))
    )
    val files = Map(
      "image-1.png" -> JiraWiki.Embed("/api/attachments/i1", image = true),
      "図.png" -> JiraWiki.Embed("/api/attachments/i2", image = true),
      "仕様.pdf" -> JiraWiki.Embed("/api/attachments/f1", image = false)
    )
    val (out, n) = JiraWiki.resolveAttachments(old, files.get).get
    assertEquals(n, 3)
    assertEquals(
      RichText.toHtml(out),
      """<img src="/api/attachments/i1" alt="image-1.png" loading="lazy">""" +
        """<p>資料は <a href="/api/attachments/f1" target="_blank" rel="noopener noreferrer nofollow">仕様.pdf</a> です</p>""" +
        // 文の一部・コードの中の名前はそのまま. 箇条書きの項目は段落から始める
        """<p>仕様.pdf を見る</p><ul><li><p></p><img src="/api/attachments/i2" alt="図.png" loading="lazy"></li></ul>""" +
        """<pre><code>仕様.pdf</code></pre><p>📎 知らない.png</p>"""
    )
    assertEquals(JiraWiki.resolveAttachments(out, files.get), None)
  }

  test("JiraWiki・ImportLinks: 「📎 名前」の名前の中の課題キーは差し替えず、差し替えてしまったものは元のキーで探す") {
    def para(nodes: Json*) = Json.obj("type" -> Json.fromString("paragraph"), "content" -> Json.fromValues(nodes))
    def text(t: String, href: Option[String] = None) = Json.obj(
      ("type" -> Json.fromString("text")) :: ("text" -> Json.fromString(t)) :: href.toList.map(h =>
        "marks" ->
          Json.arr(Json.obj("type" -> Json.fromString("link"), "attrs" -> Json.obj("href" -> Json.fromString(h))))
      )*
    )
    def doc(blocks: Json*) = Json.obj("type" -> Json.fromString("doc"), "content" -> Json.fromValues(blocks))
    // 見つからなかった添付の名前の中の課題キーは、課題リンクの差し替えで変えない（印あり・印なしとも）
    val clip =
      doc(para(text("📎 OLD-385対応.png")), para(text("📎 OLD-385対応.png", Some("jira-attachment:OLD-385対応.png"))))
    assertEquals(ImportLinks.rewrite(clip, Map("OLD-385" -> "NEW-1258")), None)
    // ほかの文の課題キーは、今までどおり差し替える
    assert(ImportLinks.rewrite(doc(para(text("OLD-385 を見る"))), Map("OLD-385" -> "NEW-1258")).isDefined)
    // 前の取り込みで差し替えてしまったもの
    val broken = doc(para(text("📎 "), text("NEW-1258", Some("/tasks/NEW-1258")), text("対応.png")))
    val files = Map("OLD-385対応.png" -> JiraWiki.Embed("/api/attachments/i1", image = true))
    assertEquals(JiraWiki.resolveAttachments(broken, files.get), None)
    val (out, n) = JiraWiki.resolveAttachments(broken, files.get, Map("NEW-1258" -> "OLD-385").get).get
    assertEquals(n, 1)
    assertEquals(RichText.toHtml(out), """<img src="/api/attachments/i1" alt="OLD-385対応.png" loading="lazy">""")
    // ふつうの文の中の課題リンクは、添付の名前として扱わない
    val prose = doc(para(text("📎 は "), text("NEW-1258", Some("/tasks/NEW-1258")), text(" を見て")))
    assertEquals(JiraWiki.resolveAttachments(prose, files.get, Map("NEW-1258" -> "OLD-385").get), None)
  }

  test("Automation: 条件と差し込みの値") {
    val ctx =
      parse("""{"task":{"key":"SKEA-1","status":{"name":"完了","category":"done"},"labels":["バグ","UI"],"spentMinutes":30,
      "assignee":null,"dueDate":"2026-11-20"},"event":{"changes":["statusId"]}}""").toOption.get
    val today = LocalDate.of(2026, 11, 15)
    def c(s: String) = Automation.parseCondition(parse(s).toOption.get).toOption.get
    assert(Automation.eval(c("""{"field":"task.status.category","op":"eq","value":"done"}"""), ctx, today))
    assert(Automation.eval(c("""{"field":"task.labels","op":"contains","value":"バグ"}"""), ctx, today))
    assert(Automation.eval(c("""{"field":"task.assignee","op":"empty"}"""), ctx, today))
    assert(Automation.eval(c("""{"field":"task.spentMinutes","op":"gt","value":"20"}"""), ctx, today))
    assert(Automation.eval(c("""{"field":"task.dueDate","op":"lt","value":"{{today+7}}"}"""), ctx, today))
    assert(Automation.eval(
      c(
        """{"all":[{"field":"task.statusId","op":"changed"},{"not":{"field":"task.labels","op":"in","value":"保留,後回し"}}]}"""
      ),
      ctx,
      today
    ))
    assert(!Automation.eval(c("""{"any":[{"field":"task.key","op":"matches","value":"^OTHER"}]}"""), ctx, today))
    assertEquals(
      Automation.render(
        "{{task.key}}: {{task.assignee.name | default:未割り当て}} / {{task.labels}} / {{today+1}}",
        ctx,
        today
      ),
      "SKEA-1: 未割り当て / バグ, UI / 2026-11-16"
    )
  }

  test("Automation: ルールの読み込み") {
    val trig = parse(
      """{"type":"status_changed","to":["完了"],"condition":{"field":"task.labels","op":"contains","value":"バグ"}}"""
    ).toOption.get
    val acts = parse("""[{"type":"comment","text":"完了: {{task.key}}"},
      {"type":"if","condition":{"field":"webResponse.status","op":"eq","value":200},"then":[{"type":"log","message":"ok"}],"else":[]},
      {"type":"web_request","url":"https://example.com/hook","body":{"key":"{{task.key}}"}}]""").toOption.get
    assert(Automation.validate(trig, acts).isRight)
    assert(Automation.validate(Json.obj("type" -> Json.fromString("nope")), acts).isLeft)
    assert(Automation.validate(trig, Json.arr()).isLeft)
  }

  test("Access: 実効権限") {
    assertEquals(Access.effective(Some(Role.View), List(Role.Edit)), Some(Role.Edit))
    assertEquals(Access.effective(None, Nil), None)
  }

  test("Role: ヘルプデスクの\"ユーザ\"（requester）は閲覧より下で、エージェントではない") {
    assert(Role.Requester < Role.View)
    assert(!Role.Requester.isAgent && Role.View.isAgent)
    assertEquals(Role.parse("requester"), Some(Role.Requester))
    assertEquals(Access.effective(Some(Role.Requester), List(Role.View)), Some(Role.View))
    // read スコープだけの APIキーでも、"ユーザ"の権限が閲覧に上がらない
    val u = User(UUID.randomUUID(), "s", "n", None, None, false, false, "Asia/Tokyo")
    val readOnly = AuthSession(u, Nil, isAdmin = false, AuthVia.ApiKey(UUID.randomUUID(), Set(Scope.Read), None))
    assertEquals(Access.limit(readOnly, Role.Requester), Role.Requester)
    assertEquals(Access.limit(readOnly, Role.Admin), Role.View)
  }

  // ---------------------------------------------------------------- 取り込みの課題リンク

  private def para(nodes: Json*): Json = Json.obj(
    "type" -> Json.fromString("doc"),
    "content" -> Json.arr(Json.obj("type" -> Json.fromString("paragraph"), "content" -> Json.fromValues(nodes)))
  )
  private def txt(t: String, marks: Json*): Json =
    Json.obj(("type" -> Json.fromString("text")) :: ("text" -> Json.fromString(t)) ::
      (if marks.isEmpty then Nil else List("marks" -> Json.fromValues(marks)))*)
  private def link(href: String): Json =
    Json.obj("type" -> Json.fromString("link"), "attrs" -> Json.obj("href" -> Json.fromString(href)))
  private def toTask(t: String, key: String): Json = txt(t, link(s"/tasks/$key"))

  test("ImportLinks: 課題の URL・Jira の記法・課題キーを、取り込んだタスクへのリンクにする") {
    val keys = Map("ABC-1" -> "SK-10", "ABC-2" -> "SK-11", "ABC-3" -> "SK-12")
    val doc = para(txt(
      "見て https://x.atlassian.net/browse/ABC-1. と [仕様|https://x.atlassian.net/browse/ABC-2?focusedCommentId=5] と ABC-3、" +
        "[ABC-1] と [https://x.atlassian.net/browse/ABC-2|https://x.atlassian.net/browse/ABC-2|smart-link] と ABC-9 と https://example.com/ABC-1"
    ))
    assertEquals(
      ImportLinks.rewrite(doc, keys),
      Some(para(
        txt("見て "),
        toTask("SK-10", "SK-10"),
        txt("."),
        txt(" と "),
        toTask("仕様", "SK-11"),
        txt(" と "),
        toTask("SK-12", "SK-12"),
        txt("、"),
        toTask("SK-10", "SK-10"),
        txt(" と "),
        toTask("SK-11", "SK-11"),
        txt(" と ABC-9 と https://example.com/ABC-1")
      ))
    )
  }

  test("ImportLinks: リンクのマーク・コード・表にない課題") {
    val keys = Map("ABC-1" -> "SK-10")
    // [文字](URL) のリンクは行き先を差し替え、文字が URL ならタスクのキーにする
    assertEquals(
      ImportLinks.rewrite(para(txt("仕様", link("https://x/browse/ABC-1"))), keys),
      Some(para(toTask("仕様", "SK-10")))
    )
    assertEquals(
      ImportLinks.rewrite(
        para(txt(
          "https://x/browse/ABC-1",
          Json.obj("type" -> Json.fromString("bold")),
          link("https://x/browse/ABC-1")
        )),
        keys
      ),
      Some(para(txt("SK-10", Json.obj("type" -> Json.fromString("bold")), link("/tasks/SK-10"))))
    )
    // ほかの URL へのリンクの中・コードの中・表にない課題はそのまま
    val same = List(
      para(txt("ABC-1 の話", link("https://example.com/"))),
      para(txt("ABC-1", Json.obj("type" -> Json.fromString("code")))),
      Json.obj(
        "type" -> Json.fromString("doc"),
        "content" -> Json.arr(Json.obj("type" -> Json.fromString("codeBlock"), "content" -> Json.arr(txt("ABC-1"))))
      ),
      para(txt("ABC-2 と https://x/browse/ABC-2 と XABC-1"))
    )
    same.foreach(d => assertEquals(ImportLinks.rewrite(d, keys), None))
    assertEquals(
      ImportLinks.keysIn(para(txt("ABC-2 と [a|https://x/browse/ABC-3]"), txt("b", link("https://x/browse/ABC-4")))),
      Set("ABC-2", "ABC-3", "ABC-4")
    )
    // Markdown から作った文書でも同じ
    assertEquals(
      ImportLinks.rewrite(RichText.fromMarkdown("[仕様](https://x/browse/ABC-1) を見る"), keys),
      Some(para(toTask("仕様", "SK-10"), txt(" を見る")))
    )
  }

  test("ImportLink: Jira の課題リンクの列の見出し") {
    assertEquals(skea.shared.ImportLink.jiraColumn("Outward issue link (Blocks)"), Some(("blocks", false)))
    assertEquals(skea.shared.ImportLink.jiraColumn("Inward issue link (Duplicate)"), Some(("duplicates", true)))
    assertEquals(skea.shared.ImportLink.jiraColumn("Outward issue link (Cloners)"), Some(("clones", false)))
    assertEquals(skea.shared.ImportLink.jiraColumn("Inward issue link (Problem/Incident)"), Some(("relates", true)))
    assertEquals(skea.shared.ImportLink.jiraColumn("Issue key"), None)
  }

  test("Schedule: Jira の自動化と同じスケジュール（毎日・毎週・平日・毎月・カスタム・開始・終了・回数）") {
    import java.time.*
    val tokyo = ZoneId.of("Asia/Tokyo")
    def at(s: String) = LocalDateTime.parse(s).atZone(tokyo).toInstant
    def fmt(i: Instant) = i.atZone(tokyo).toLocalDateTime.toString
    def sc(js: String) = Schedule.parse(parse(js).toOption.get.hcursor).fold(e => fail(e), identity)
    def runs(js: String, from: String, n: Int = 3, anchor: String = "2026-12-01T09:00", done: Int = 0) =
      sc(js).upcoming(at(from), at(anchor), tokyo, n, done).map(fmt)
    // 2026-12-03 は木曜日
    assertEquals(
      runs("""{"freq":"daily","time":"22:00","zone":"Asia/Tokyo"}""", "2026-12-03T08:00"),
      List("2026-12-03T22:00", "2026-12-04T22:00", "2026-12-05T22:00")
    )
    assertEquals(
      runs("""{"freq":"weekly","time":"22:00","days":[4]}""", "2026-12-03T22:00"),
      List("2026-12-10T22:00", "2026-12-17T22:00", "2026-12-24T22:00")
    )
    // 平日: 金曜のあとは月曜
    assertEquals(
      runs("""{"freq":"weekdays","time":"09:30"}""", "2026-12-04T10:00", 2),
      List("2026-12-07T09:30", "2026-12-08T09:30")
    )
    // 毎月 31 日: 31 日のない月は末日
    assertEquals(
      runs("""{"freq":"monthly","time":"10:00","monthly":"day","dayOfMonth":31}""", "2027-01-31T11:00", 3),
      List("2027-02-28T10:00", "2027-03-31T10:00", "2027-04-30T10:00")
    )
    // 第 2 火曜・最終金曜
    assertEquals(
      runs("""{"freq":"monthly","time":"10:00","monthly":"weekday","nth":2,"weekday":2}""", "2026-12-01T00:00", 2),
      List("2026-12-08T10:00", "2027-01-12T10:00")
    )
    assertEquals(
      runs("""{"freq":"monthly","time":"18:00","monthly":"weekday","nth":-1,"weekday":5}""", "2026-12-01T00:00", 2),
      List("2026-12-25T18:00", "2027-01-29T18:00")
    )
    // カスタム: 2 週ごとの月・水（数えはじめの週から）、3 日ごと、2 か月ごとの 15 日、6 時間ごと
    assertEquals(
      runs("""{"freq":"custom","time":"08:00","every":2,"unit":"week","days":[1,3]}""", "2026-12-01T00:00", 4),
      List("2026-12-02T08:00", "2026-12-14T08:00", "2026-12-16T08:00", "2026-12-28T08:00")
    )
    assertEquals(
      runs("""{"freq":"custom","time":"07:00","every":3,"unit":"day"}""", "2026-12-01T08:00", 2),
      List("2026-12-04T07:00", "2026-12-07T07:00")
    )
    assertEquals(
      runs(
        """{"freq":"custom","time":"09:00","every":2,"unit":"month","monthly":"day","dayOfMonth":15}""",
        "2026-12-01T00:00",
        2
      ),
      List("2026-12-15T09:00", "2027-02-15T09:00")
    )
    assertEquals(
      runs("""{"freq":"custom","every":6,"unit":"hour"}""", "2026-12-01T10:00", 2),
      List("2026-12-01T15:00", "2026-12-01T21:00")
    )
    // 開始日時より前は動かない、終了日の翌日以降も動かない、N 回で終わる（残りの回数）
    assertEquals(
      runs(
        """{"freq":"daily","time":"09:00","start":"2026-12-10T00:00","endDate":"2026-12-11"}""",
        "2026-12-01T00:00",
        5
      ),
      List("2026-12-10T09:00", "2026-12-11T09:00")
    )
    assertEquals(
      runs("""{"freq":"daily","time":"09:00","maxRuns":3}""", "2026-12-01T00:00", 10, done = 1),
      List("2026-12-01T09:00", "2026-12-02T09:00")
    )
    // 入力の誤り
    assert(Schedule.parse(parse("""{"freq":"weekly","time":"09:00","days":[]}""").toOption.get.hcursor).isLeft)
    assert(Schedule.parse(parse("""{"freq":"daily","time":"9時"}""").toOption.get.hcursor).isLeft)
    assert(Schedule.parse(parse("""{"freq":"custom","every":1,"unit":"minute"}""").toOption.get.hcursor).isLeft)
    // 以前の形（毎日の time・intervalMinutes）も読み、止まっていた間の分は 1 回だけ動く
    val daily = Automation.parseTrigger(parse("""{"type":"scheduled","time":"09:00"}""").toOption.get).toOption.get._1
      .asInstanceOf[Automation.Trigger.Scheduled]
    assert(Automation.scheduledDue(
      daily,
      at("2026-12-02T09:00"),
      at("2026-12-03T09:01"),
      tokyo,
      at("2026-12-01T00:00")
    ))
    assert(!Automation.scheduledDue(
      daily,
      at("2026-12-03T09:01"),
      at("2026-12-03T20:00"),
      tokyo,
      at("2026-12-01T00:00")
    ))
    val limited = Automation.parseTrigger(
      parse("""{"type":"scheduled","schedule":{"freq":"daily","time":"09:00","maxRuns":2}}""").toOption.get
    )
      .toOption.get._1.asInstanceOf[Automation.Trigger.Scheduled]
    assert(!Automation.scheduledDue(
      limited,
      at("2026-12-02T09:00"),
      at("2026-12-03T09:01"),
      tokyo,
      at("2026-12-01T00:00"),
      runs = 2
    ))
  }

  test("Automation: 日付の書式（date:）と、create_task のスプリント・種類・優先度・Jira の記法") {
    val today = LocalDate.of(2026, 12, 31)
    assertEquals(Automation.render("月次処理：{{today+1 | date:yyyy-MM}}月分", Json.obj(), today), "月次処理：2027-01月分")
    assertEquals(Automation.render("{{today | date:yyyy年M月d日}}", Json.obj(), today), "2026年12月31日")
    // 月・週・年の単位（月末から 1 か月後は翌月の末日）
    assertEquals(
      Automation.render("{{today+1m}} {{today-1w}} {{today+1y}} {{today+2d}}", Json.obj(), today),
      "2027-01-31 2026-12-24 2027-12-31 2027-01-02"
    )
    assertEquals(Automation.render("{{today+2m}}", Json.obj(), today), "2027-02-28")
    // 日時の書式は指定のタイムゾーンで（UTC の 15 時は日本の翌日 0 時）
    val ctx = Json.obj("at" -> Json.fromString("2026-12-31T15:00:00Z"))
    assertEquals(
      Automation.render("{{at | date:yyyy-MM-dd HH:mm}}", ctx, today, java.time.ZoneId.of("Asia/Tokyo")),
      "2027-01-01 00:00"
    )
    assertEquals(
      Automation.render(
        "{{task.title | date:yyyy}}",
        Json.obj("task" -> Json.obj("title" -> Json.fromString("日付でない"))),
        today
      ),
      "日付でない"
    )
    val a = Automation.parseActions(parse(
      """[{"type":"create_task","title":"t","sprint":"active","taskType":"タスク","priority":"high","markup":"jira"}]"""
    ).toOption.get)
    assertEquals(
      a.map(_.head),
      Right(Automation.Action.CreateTask(
        "t",
        None,
        None,
        None,
        None,
        Some("active"),
        Some("タスク"),
        Some("high"),
        Some("jira")
      ))
    )
  }

  test("RichText: 外のサーバーの画像は読み込まずにリンクにする・本文が参照する添付") {
    val a = UUID.randomUUID()
    val doc = parse(s"""{"type":"doc","content":[
      {"type":"image","attrs":{"src":"https://tracker.example.com/p.png","alt":"図"}},
      {"type":"image","attrs":{"src":"/api/attachments/$a"}}
    ]}""").toOption.get
    assertEquals(
      RichText.toHtml(doc),
      s"""<a href="https://tracker.example.com/p.png" target="_blank" rel="noopener noreferrer nofollow">🖼 図</a>""" +
        s"""<img src="/api/attachments/$a" alt="" loading="lazy">"""
    )
    assertEquals(RichText.attachmentRefs(doc), Set(a))
  }

  test("Automation: matches は長い式・時間のかかる式を打ち切る") {
    assert(Automation.regexFind("^SKEA-\\d+$", "SKEA-12"))
    assert(!Automation.regexFind("(", "x"), "書き方の誤りは一致しない")
    assert(!Automation.regexFind("a" * (Automation.RegexMaxPattern + 1), "a"), "長すぎる式")
    val start = System.nanoTime()
    assert(!Automation.regexFind("(a+)+$", "a" * 5000 + "b"), "後戻りが爆発する式")
    assert((System.nanoTime() - start) / 1000000 < 5000, "打ち切られる")
  }
}
