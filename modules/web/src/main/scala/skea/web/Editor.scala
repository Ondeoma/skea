package skea.web

import io.circe.Json
import io.circe.parser.parse
import io.github.ondeoma.scalactive.st.EventValues.*
import org.scalajs.dom
import sbirds.web.TextColors
import skea.shared.*

import java.util.UUID
import scala.concurrent.Future
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js
import scala.scalajs.js.JSConverters.*
import scala.scalajs.js.annotation.JSGlobal

/** エディタ（frontend/src/editor.js. Tiptap を呼ぶ所だけ）. */
@js.native
@JSGlobal("skeaEditor")
private object EditorFacade extends js.Object {
  def create(area: dom.Element, opts: js.Object): TiptapHandle = js.native
}

/** editor.js の createEditor の戻り値. */
@js.native
private trait TiptapHandle extends js.Object {
  def getJSON(): js.Any = js.native
  def setJSON(j: js.Any): Unit = js.native
  def isEmpty(): Boolean = js.native
  def clear(): Unit = js.native
  def focus(): Unit = js.native
  def insertText(t: String): Unit = js.native
  def destroy(): Unit = js.native

  /** steps（[[コマンド名, ...引数], ...]）を1つの変更として続けて行う. */
  def run(steps: js.Array[js.Array[js.Any]]): Unit = js.native

  /** range（入力した「/…」）を消して steps を行う（文字のある行では次の行に入れる）. */
  def block(range: js.Any, steps: js.Array[js.Array[js.Any]]): Unit = js.native
  def editLink(): Unit = js.native
  def uploadFiles(files: js.Array[dom.File], pos: js.Any): js.Promise[Int] = js.native
  def insertFile(file: js.Object): Unit = js.native
  def caret(): js.Dynamic = js.native
  def isActive(tpe: String, attrs: js.Any): Boolean = js.native
  def attrs(tpe: String): js.Dynamic = js.native
  def isEditable(): Boolean = js.native
  def width(): Double = js.native
  def onUpdate(f: js.Function0[Unit]): Unit = js.native
}

/** 画面から使うエディタの操作（中身の取得・設定など）. */
final class EditorHandle private[web] (h: TiptapHandle, el: dom.Element) {
  def getJSON(): js.Any = h.getJSON()
  def setJSON(j: js.Any): Unit = h.setJSON(j)
  def isEmpty(): Boolean = h.isEmpty()
  def clear(): Unit = h.clear()
  def focus(): Unit = h.focus()

  /** カーソルの位置に文字を入れる（絵文字・カスタム絵文字の「:名前:」）. */
  def insertText(t: String): Unit = h.insertText(t)

  /** ファイルを上げて、カーソルの位置に入れる（上げられた数を返す. 失敗は 1 件ずつ知らせる）. */
  def upload(files: List[dom.File]): Future[Int] = h.uploadFiles(files.toJSArray, null).toFuture
  def destroy(): Unit = { h.destroy(); el.innerHTML = ""; el.classList.remove("sk-editor") }
}

object Editor {

  private val MenuHint = "「/」でメニュー"

  def toJs(j: Json): js.Any = js.JSON.parse(j.noSpaces)

  def fromJs(a: js.Any): Json = parse(js.JSON.stringify(a)).getOrElse(Json.Null)

  /** コードブロックで選べる言語（id → 表示名）. lowlight の common と scala・dockerfile. 表示（.rich）の言語名にも使う. */
  val languageNames: Map[String, String] = Map(
    "plaintext" -> "プレーンテキスト",
    "bash" -> "Bash / シェル",
    "c" -> "C",
    "cpp" -> "C++",
    "csharp" -> "C#",
    "css" -> "CSS",
    "diff" -> "Diff",
    "go" -> "Go",
    "graphql" -> "GraphQL",
    "ini" -> "INI / TOML",
    "java" -> "Java",
    "javascript" -> "JavaScript",
    "json" -> "JSON",
    "kotlin" -> "Kotlin",
    "less" -> "Less",
    "lua" -> "Lua",
    "makefile" -> "Makefile",
    "markdown" -> "Markdown",
    "objectivec" -> "Objective-C",
    "perl" -> "Perl",
    "php" -> "PHP",
    "python" -> "Python",
    "r" -> "R",
    "ruby" -> "Ruby",
    "rust" -> "Rust",
    "scala" -> "Scala",
    "dockerfile" -> "Dockerfile",
    "scss" -> "SCSS",
    "shell" -> "シェルセッション",
    "sql" -> "SQL",
    "swift" -> "Swift",
    "typescript" -> "TypeScript",
    "vbnet" -> "VB.NET",
    "xml" -> "HTML / XML",
    "yaml" -> "YAML"
  )

  private def localeCompare(a: String, b: String): Int = a.asInstanceOf[js.Dynamic].localeCompare(b).asInstanceOf[Int]

  private lazy val languages: js.Array[js.Object] =
    languageNames.toList.sortWith((a, b) => localeCompare(a._2, b._2) < 0)
      .map((id, label) => js.Dynamic.literal(id = id, label = label).asInstanceOf[js.Object]).toJSArray

  private def step(name: String, args: js.Any*): js.Array[js.Any] = ((name: js.Any) +: args).toJSArray
  private def steps(ss: js.Array[js.Any]*): js.Array[js.Array[js.Any]] = ss.toJSArray

  /** ツールバーのボタン（名前・表示（HTML）・説明・押したとき・押された状態か）. */
  private final case class Tool(label: String,
                                title: String,
                                run: TiptapHandle => Unit,
                                active: TiptapHandle => Boolean = _ => false)

  private def tool(label: String,
                   title: String,
                   cmd: String,
                   tpe: String,
                   attrs: js.UndefOr[js.Object] = js.undefined): Tool =
    Tool(label, title, h => h.run(steps(attrs.fold(step(cmd))(a => step(cmd, a)))), h => h.isActive(tpe, attrs.orNull))

  private def level(n: Int): js.Object = js.Dynamic.literal(level = n)
  private val table3x3 = js.Dynamic.literal(rows = 3, cols = 3, withHeaderRow = true)

  /** None は区切り. */
  private val tools: List[Option[Tool]] = List(
    Some(tool("<b>B</b>", "太字 (Ctrl+B)", "toggleBold", "bold")),
    Some(tool("<i>I</i>", "斜体 (Ctrl+I)", "toggleItalic", "italic")),
    Some(tool("<s>S</s>", "取り消し線", "toggleStrike", "strike")),
    Some(tool("&lt;/&gt;", "コード", "toggleCode", "code")),
    None,
    Some(tool("H2", "見出し", "toggleHeading", "heading", level(2))),
    Some(tool("H3", "小見出し", "toggleHeading", "heading", level(3))),
    Some(tool("•", "箇条書き", "toggleBulletList", "bulletList")),
    Some(tool("1.", "番号付きリスト", "toggleOrderedList", "orderedList")),
    Some(tool("☑", "ToDo", "toggleTaskList", "taskList")),
    Some(tool("❝", "引用", "toggleBlockquote", "blockquote")),
    Some(tool("{ }", "コードブロック", "toggleCodeBlock", "codeBlock")),
    None,
    Some(Tool("🔗", "リンク", _.editLink(), _.isActive("link", null))),
    Some(Tool("▦", "表", _.run(steps(step("insertTable", table3x3)))))
  )

  /** 「/」で開くメニューの項目. keys は検索に使う読み・英語. */
  private final case class Slash(icon: String, label: String, hint: String, keys: String, iconClass: String = "")(
    val run: (TiptapHandle, js.Any) => Unit)

  private def slashBlock(icon: String, label: String, hint: String, keys: String)(ss: js.Array[js.Any]*): Slash =
    Slash(icon, label, hint, keys)((h, range) => h.block(range, steps(ss*)))

  private def slashItems(upload: Boolean, pickFile: () => Unit, quoteFile: Option[() => Unit]): List[Slash] = List(
    slashBlock("H2", "見出し", "大きな見出し", "heading h2 midashi みだし")(step("setNode", "heading", level(2))),
    slashBlock("H3", "小見出し", "小さな見出し", "heading h3 komidashi こみだし")(step("setNode", "heading", level(3))),
    slashBlock("¶", "本文", "普通の段落", "paragraph text honbun ほんぶん")(step("setParagraph")),
    slashBlock("•", "箇条書き", "", "bullet list ul kajougaki かじょうがき")(step("toggleBulletList")),
    slashBlock("1.", "番号付きリスト", "", "ordered number list ol bangou ばんごう")(step("toggleOrderedList")),
    slashBlock("☑", "ToDo", "チェックボックス付きのリスト", "todo task check")(step("toggleTaskList")),
    slashBlock("❝", "引用", "", "quote blockquote inyou いんよう")(step("toggleBlockquote")),
    slashBlock("{ }", "コードブロック", "言語を選んでハイライト", "code block kodo こーど")(step("toggleCodeBlock")),
    slashBlock("▦", "表", "3×3 の表", "table hyou ひょう")(step("insertTable", table3x3)),
    slashBlock("―", "区切り線", "", "hr horizontal rule divider kugiri くぎり")(step("setHorizontalRule")),
    Slash("🔗", "リンク", "", "link url rinku りんく")((h, range) => {
      h.run(steps(step("deleteRange", range))); h.editLink()
    })
  ) ++
    Option.when(upload)(Slash("", "画像・ファイル", "添付して埋め込む", "image file gazou がぞう upload", "ico ico-image")((h, range) => {
      h.run(steps(step("deleteRange", range))); pickFile()
    })).toList ++
    quoteFile.map(quote =>
      Slash("📂", "添付済みのファイル", "選んで引用する", "file attachment tenpu てんぷ inyou いんよう quote")((h, range) => {
        h.run(steps(step("deleteRange", range))); quote()
      })
    ).toList ++ List(
      Slash("@", "メンション", "ユーザーに通知する", "mention user")((h, range) =>
        h.run(steps(step("deleteRange", range), step("insertContent", "@")))
      )
    )

  /** editor.js に渡すファイル（本文に入れる URL・名前・画像か）. */
  private def fileRef(a: AttachmentDto): js.Object =
    js.Dynamic.literal(
      url = a.url,
      name = a.fileName,
      image = a.contentType.startsWith("image/")
    ).asInstanceOf[js.Object]

  private def button(label: String, title: String, active: Boolean = false)(f: () => Unit): dom.HTMLButtonElement = {
    val b = dom.document.createElement("button").asInstanceOf[dom.HTMLButtonElement]
    b.`type` = "button"
    b.className = "sk-tb" + (if (active) " active" else "")
    b.innerHTML = label
    b.title = title
    b.addEventListener("mousedown", (e: dom.Event) => e.preventDefault())
    b.addEventListener("click", (_: dom.Event) => f())
    b
  }

  private def span(cls: String, text: String = ""): dom.HTMLElement = {
    val s = dom.document.createElement("span").asInstanceOf[dom.HTMLElement]
    s.className = cls
    s.textContent = text
    s
  }

  /**
   * 入力中の文字（@ や /）の下に出す候補の一覧（Tiptap の Suggestion の render）. 項目は {label, icon?, iconClass?, hint?}.
   */
  private def popup(emptyText: String): js.Function0[js.Object] = () => {
    var box: Option[dom.HTMLElement] = None
    var items = js.Array[js.Dynamic]()
    var selected = 0
    var command: js.Dynamic = null
    def str(v: js.Dynamic): String = if (js.isUndefined(v) || v == null) "" else v.toString
    def draw(): Unit = box.foreach { b =>
      b.innerHTML = ""
      if (items.isEmpty) b.appendChild(dom.document.createElement("div").asInstanceOf[dom.HTMLElement].tap(e => {
        e.className = "sk-mention-empty"; e.textContent = emptyText
      }))
      else items.zipWithIndex.foreach {
        (it, i) =>
          val btn = dom.document.createElement("button").asInstanceOf[dom.HTMLButtonElement]
          btn.`type` = "button"
          btn.className = "sk-mention-item" + (if (i == selected) " selected" else "")
          val (icon, iconClass) = (str(it.icon), str(it.iconClass))
          if (icon.nonEmpty || iconClass.nonEmpty) {
            val ic = span("sk-pop-icon")
            if (iconClass.nonEmpty) ic.appendChild(span(iconClass)) else ic.textContent = icon
            btn.appendChild(ic)
          }
          btn.appendChild(span("", str(it.label)))
          if (str(it.hint).nonEmpty) btn.appendChild(span("sk-pop-hint", str(it.hint)))
          btn.addEventListener(
            "mousedown",
            (ev: dom.Event) => { ev.preventDefault(); if (command != null) command(it) }
          )
          b.appendChild(btn)
          if (i == selected) btn.asInstanceOf[js.Dynamic].scrollIntoView(js.Dynamic.literal(block = "nearest"))
      }
    }
    def place(rect: js.Dynamic): Unit = box.foreach { b =>
      if (!js.isUndefined(rect) && rect != null) {
        val r = rect().asInstanceOf[dom.DOMRect]
        if (r != null && !js.isUndefined(r)) {
          b.style.left = s"${math.min(r.left + dom.window.scrollX, dom.window.scrollX + dom.window.innerWidth - 260)}px"
          b.style.top = s"${r.bottom + dom.window.scrollY + 4}px"
        }
      }
    }
    def take(props: js.Dynamic): Unit = {
      items = props.items.asInstanceOf[js.Array[js.Dynamic]]; selected = 0; command = props.command
      draw(); place(props.clientRect)
    }
    def close(): Unit = { box.foreach(_.remove()); box = None }
    js.Dynamic.literal(
      onStart = (
        (props: js.Dynamic) => {
          val b = dom.document.createElement("div").asInstanceOf[dom.HTMLElement]
          b.className = "sk-mention-box"
          dom.document.body.appendChild(b)
          box = Some(b)
          take(props)
        }): js.Function1[js.Dynamic, Unit],
      onUpdate = ((props: js.Dynamic) => take(props)): js.Function1[js.Dynamic, Unit],
      onKeyDown = (
        (p: js.Dynamic) => {
          val n = math.max(items.length, 1)
          // 変換を確定する Enter などは、候補を選ぶ操作にしない
          if (p.event.asInstanceOf[dom.Event].composing) false
          else p.event.asInstanceOf[dom.KeyboardEvent].key match {
            case "ArrowDown" => selected = (selected + 1) % n; draw(); true
            case "ArrowUp" => selected = (selected + items.length - 1) % n; draw(); true
            case "Enter" | "Tab" if selected < items.length => command(items(selected)); true
            case "Escape" => close(); true
            case _ => false
          }
        }): js.Function1[js.Dynamic, Boolean],
      onExit = (() => close()): js.Function0[Unit]
    )
  }

  // HTMLElement の hidden（scalajs-dom に無いので動的に設定する）
  private def hide(e: dom.HTMLElement, v: Boolean): Unit = e.asInstanceOf[js.Dynamic].hidden = v

  extension [A](a: A) {
    private def tap(f: A => Unit): A = { f(a); a }
  }

  /** 選んでいるものに応じたツールバー（画像の寄せ方向・大きさ、表のセルの色・行と列）. */
  private def contextBar(h: TiptapHandle, bar: dom.HTMLElement): () => Unit = () => {
    bar.innerHTML = ""
    def run(ss: js.Array[js.Any]*): () => Unit = () => h.run(steps(ss*))
    def label(t: String) = span("sk-ctx-label", t)
    def sep() = span("sk-sep")
    if (!h.isEditable()) hide(bar, true)
    else if (h.isActive("image", null)) {
      val align = Option(h.attrs("image").align).filterNot(js.isUndefined).map(_.toString)
      def setAlign(v: String | Null) =
        run(step("updateAttributes", "image", js.Dynamic.literal(align = v.asInstanceOf[js.Any])))
      def width(ratio: Option[Double]) = () => {
        val area = Option(h.width()).filter(_ > 0).getOrElse(600.0)
        val a = ratio.fold(js.Dynamic.literal(width = null, height = null))(r =>
          js.Dynamic.literal(width = math.round((area - 24) * r).toDouble, height = null)
        )
        h.run(steps(step("updateAttributes", "image", a)))
      }
      List(
        label("画像"),
        button("⇤", "左寄せ", align.forall(_ == "left"))(setAlign(null)),
        button("↔", "中央", align.contains("center"))(setAlign("center")),
        button("⇥", "右寄せ", align.contains("right"))(setAlign("right")),
        sep(),
        button("小", "幅 25%")(width(Some(0.25))),
        button("中", "幅 50%")(width(Some(0.5))),
        button("大", "幅 75%")(width(Some(0.75))),
        button("全幅", "幅 100%")(width(Some(1))),
        button("元", "元の大きさ")(width(None)),
        sep(),
        button("🗑", "画像を削除")(run(step("deleteSelection")))
      ).foreach(bar.appendChild)
      hide(bar, false)
    } else if (h.isActive("table", null)) {
      def bg(tpe: String) = Option(h.attrs(tpe).backgroundColor).filterNot(js.isUndefined).map(_.toString)
      val cur = bg("tableCell").orElse(bg("tableHeader"))
      def color(id: String | Null) = run(step("setCellAttribute", "backgroundColor", id.asInstanceOf[js.Any]))
      (List(label("セルの色"), button("""<span class="sk-swatch none"></span>""", "なし", cur.isEmpty)(color(null))) ++
        TextColors.colors.map((id, name) =>
          button(s"""<span class="sk-swatch" data-bg="$id"></span>""", name, cur.contains(id))(color(id))
        ) ++
        List(
          sep(),
          label("行"),
          button("＋↑", "上に行を追加")(run(step("addRowBefore"))),
          button("＋↓", "下に行を追加")(run(step("addRowAfter"))),
          button("－", "行を削除")(run(step("deleteRow"))),
          sep(),
          label("列"),
          button("＋←", "左に列を追加")(run(step("addColumnBefore"))),
          button("＋→", "右に列を追加")(run(step("addColumnAfter"))),
          button("－", "列を削除")(run(step("deleteColumn"))),
          sep(),
          button("見出し行", "先頭の行を見出しにする／戻す")(run(step("toggleHeaderRow"))),
          button("🗑", "表を削除")(run(step("deleteTable")))
        )).foreach(bar.appendChild)
      hide(bar, false)
    } else hide(bar, true)
  }

  /**
   * エディタを作る. projectId を渡すと @メンションの候補をそのプロジェクトのメンバーから出す.
   * 画像・ファイルの貼り付け・ドロップは uploadUrl に送る（省略時は taskId のタスクの添付. ヘルプデスクの窓口では窓口の API の URL を渡す）.
   * files を渡すと、添付済みのファイルを一覧から選んで本文に引用できる（開くたびに読む）.
   * mentionUrl を渡すと、メンションの候補はその URL が返す人（MentionOptionDto）だけにする（ヘルプデスクの窓口）.
   */
  def create(el: dom.Element,
             content: Option[Json],
             placeholder: String,
             projectId: Option[UUID],
             taskId: Option[UUID],
             onSubmit: () => Unit,
             autofocus: Boolean = false,
             onChange: Json => Unit = _ => (),
             uploadUrl: Option[String] = None,
             mentionUrl: Option[String] = None,
             files: Option[() => Future[List[AttachmentDto]]] = None): EditorHandle = {
    el.classList.add("sk-editor")
    def div(cls: String) = dom.document.createElement("div").asInstanceOf[dom.HTMLElement].tap(_.className = cls)
    val toolbar = div("sk-toolbar")
    val ctxBar = div("sk-toolbar sk-ctx")
    hide(ctxBar, true)
    val area = div("sk-area")
    el.appendChild(toolbar)
    el.appendChild(ctxBar)
    el.appendChild(area)
    val fileInput = dom.document.createElement("input").asInstanceOf[dom.HTMLInputElement]
    fileInput.`type` = "file"
    fileInput.multiple = true
    fileInput.style.display = "none"
    val pickFile = () => fileInput.click()

    // メンションの候補: 人と、まとめて届くグループ・役割（「グループ・3人」のように出す）.
    // 人は、打った文字で名前かメールアドレスを部分一致で絞る（メールアドレスは画面に渡さず、サーバーで絞る）.
    // mentionUrl があれば（ヘルプデスクの窓口）、そこが返す人だけ. タスクの画面では、そのタスクを窓口で見られる"ユーザ"も出す
    def withQ(url: String, q: String): String =
      if (q.isEmpty) url else s"$url?q=${js.URIUtils.encodeURIComponent(q)}"
    def extra(q: String): Future[List[MentionOptionDto]] = mentionUrl match {
      case Some(url) => Api.get[List[MentionOptionDto]](withQ(url, q)).recover(_ => Nil)
      case None => taskId.filter(_ => projectId.isDefined).fold(Future.successful(List.empty[MentionOptionDto]))(tid =>
          Api.get[List[UserBrief]](withQ(s"/api/tasks/$tid/viewers", q)).map(_.map(u =>
            MentionOptionDto(u.id, u.name, u.avatarUrl, agent = false)
          )).recover(_ => Nil)
        )
    }
    // 上に出す人（タスクの担当・最近コメントした人など. エディタごとに 1 度だけ読む）
    lazy val near: Future[List[UUID]] =
      projectId.filter(_ => mentionUrl.isEmpty).fold(Future.successful(List.empty[UUID]))(p =>
        Api.get[List[UUID]](s"/api/projects/$p/mention-near" + taskId.fold("")(t => s"?task=$t")).recover(_ => Nil)
      )
    val mentions: js.Function1[String, js.Promise[js.Array[js.Object]]] = (q0: String) => {
      val q = q0.trim
      val people = projectId.filter(_ => mentionUrl.isEmpty).fold(Future.successful(List.empty[UserBrief]))(p =>
        if (q.isEmpty) Store.audience(p)
        else Api.get[List[UserBrief]](withQ(s"/api/projects/$p/audience", q)).recover(_ => Nil)
      ).zip(near).map((us, n) => sbirds.shared.MentionRank.sort(us, _.id, _.name, n, Store.me.v.map(_.id), q))
      val groups =
        if (mentionUrl.isDefined) Future.successful(List.empty[MentionGroupDto])
        else
          projectId.fold(Future.successful(List.empty[MentionGroupDto]))(p => Store.mentionGroups(p).recover(_ => Nil))
      people.zip(groups).zip(extra(q)).map {
        case ((us, gs), xs) =>
          val ids = us.map(_.id).toSet
          (us.map(u => js.Dynamic.literal(id = u.id.toString, label = u.name)) ++
            xs.filterNot(x => ids(x.id)).map(x =>
              js.Dynamic.literal(id = x.id.toString, label = x.name, hint = if (x.agent) "エージェント" else "ユーザ")
            ) ++
            gs.filter(g => sbirds.shared.TextFold.contains(g.name, q)).map(g =>
              js.Dynamic.literal(
                id = g.id,
                label = g.name,
                icon = "👥",
                hint = s"${if (g.id.startsWith("r:")) "役割" else "グループ"}・${g.count}人"
              )
            ))
            .take(12).map(_.asInstanceOf[js.Object]).toJSArray
      }.toJSPromise
    }
    val hint = span("sk-tb-hint", MenuHint)
    def showHint(sending: Int): Unit = {
      hint.textContent = if (sending == 0) MenuHint else "アップロード中…"
      hint.classList.toggle("busy", sending > 0)
    }
    val uploadTo = uploadUrl.orElse(taskId.map(tid => s"/api/tasks/$tid/attachments"))
    val upload: js.Any = uploadTo match {
      case None => null
      case Some(url) =>
        // アップロード中は案内の欄に出す. 終わる前に同じファイルをもう一度付けても、二重には上げない（null は何も入れない）
        var sending = Set.empty[(String, Double, Double)]
        val f: js.Function1[dom.File, js.Promise[js.Object]] = (file: dom.File) => {
          val id = (file.name, file.size.toDouble, file.lastModified.toDouble)
          if (sending(id)) js.Promise.resolve[js.Object](null)
          else {
            sending += id
            showHint(sending.size)
            Api.postFile[AttachmentDto](url, file, file.name).map(a => fileRef(a)).andThen { case _ =>
              sending -= id
              showHint(sending.size)
            }.toJSPromise
          }
        }
        f
    }
    var handle: TiptapHandle = null
    def quoteFile(load: () => Future[List[AttachmentDto]], left: Double, top: Double, bottom: Double): Unit =
      FilePicker.open(load(), left, top, bottom, () => handle.run(js.Array()))(a => handle.insertFile(fileRef(a)))
    val slash = slashItems(
      uploadTo.isDefined,
      pickFile,
      files.map(load =>
        () => {
          val c = handle.caret()
          quoteFile(load, c.left.asInstanceOf[Double], c.top.asInstanceOf[Double], c.bottom.asInstanceOf[Double])
        }
      )
    )
    val slashFn: js.Function1[String, js.Array[js.Object]] = (query: String) => {
      val q = sbirds.shared.TextFold(query.trim)
      slash.filter(i => q.isEmpty || sbirds.shared.TextFold(i.label).contains(q) || i.keys.contains(q)).take(12).map {
        i =>
          js.Dynamic.literal(
            icon = i.icon,
            label = i.label,
            hint = i.hint,
            iconClass = i.iconClass,
            run = ((range: js.Any) => i.run(handle, range)): js.Function1[js.Any, Unit]
          ).asInstanceOf[js.Object]
      }.toJSArray
    }
    val o = js.Dynamic.literal(
      content = content.map(toJs).getOrElse(null),
      placeholder = placeholder,
      languages = languages,
      cellColors = TextColors.colors.map(_._1).toJSArray,
      mentions = mentions,
      slashItems = slashFn,
      popup = ((empty: String) => popup(empty)): js.Function1[String, js.Function0[js.Object]],
      upload = upload,
      taskKeys = ((text: String) =>
        TaskLinks.typed(text).map((at, length, key) =>
          js.Dynamic.literal(at = at, length = length, key = key).asInstanceOf[js.Object]
        ).toJSArray): js.Function1[String, js.Array[js.Object]],
      taskOfLink = ((href: String, text: String) =>
                      TaskLinks.ofLink(href, text).orNull): js.Function2[String, String, String],
      taskOfPath = ((href: String) => TaskLinks.ofHref(href).orNull): js.Function1[String, String],
      existingTasks = ((keys: js.Array[String]) =>
        TaskLinks.existing(keys.toList).map(_.toJSArray).toJSPromise): js.Function1[
        js.Array[String],
        js.Promise[js.Array[String]]
      ],
      taskChip = ((key: String) => TaskLinks.inEditor(key)): js.Function1[String, dom.HTMLElement],
      autofocus = autofocus,
      prompt = (
        (m: String, d: String) => Dialog.promptJs(m, d)): js.Function2[String, String, js.Promise[js.Any]],
      alert = ((m: String) => Dialog.alert(m)): js.Function1[String, Unit],
      onSubmit = (() => onSubmit()): js.Function0[Unit],
      onChange = ((j: js.Any) => onChange(fromJs(j))): js.Function1[js.Any, Unit]
    )
    handle = EditorFacade.create(area, o.asInstanceOf[js.Object])
    val h = handle

    // ツールバー
    fileInput.addEventListener(
      "change",
      (_: dom.Event) => {
        val fs = fileInput.files
        h.uploadFiles((0 until fs.length).map(fs(_)).toJSArray, null); fileInput.value = ""
      }
    )
    toolbar.appendChild(fileInput)
    val buttons =
      (tools ++ Option.when(uploadTo.isDefined)(Some(Tool(
        """<span class="ico ico-image"></span>""",
        "画像・ファイルを添付",
        _ => pickFile()
      )))).flatMap {
        case None => toolbar.appendChild(span("sk-sep")); None
        case Some(t) => Some(button(t.label, t.title)(() => t.run(h)).tap(toolbar.appendChild) -> t)
      }
    // 文字の色は、太字などのまとまりの最後に置く
    val color = new TextColors.Button(() => TextColors.of(h.attrs(TextColors.Mark)), c => h.run(TextColors.steps(c)))
    toolbar.insertBefore(color.el, toolbar.querySelector(".sk-sep"))
    files.foreach { load =>
      lazy val b: dom.HTMLButtonElement = button("📂", "添付済みのファイルを引用")(() => {
        val r = b.getBoundingClientRect()
        quoteFile(load, r.left, r.top, r.bottom)
      })
      toolbar.appendChild(b)
    }
    toolbar.appendChild(hint)
    val refresh = () => {
      buttons.foreach((b, t) => b.classList.toggle("active", t.active(h)))
      color.refresh()
    }
    val ctx = contextBar(h, ctxBar)
    h.onUpdate(() => { refresh(); ctx() })
    ctx()
    new EditorHandle(h, el)
  }

}
