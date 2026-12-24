package skea.web

import io.github.ondeoma.scalactive.st.EventValues.*
import org.scalajs.dom
import skea.shared.*

import scala.concurrent.Future
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js
import scala.util.{Failure, Success}

/** 添付済みのファイルを一覧から選ぶ小さな窓（エディタの「添付済みのファイルを引用」）. 名前で絞れ、新しいものから並べる. */
object FilePicker {

  /** 窓の高さの上限の目安（editor.css の .sk-files-list の高さ＋入力欄）. */
  private val MaxHeight = 320

  private def el[E <: dom.HTMLElement](tag: String, cls: String, text: String = ""): E = {
    val e = dom.document.createElement(tag).asInstanceOf[E]
    e.className = cls
    e.textContent = text
    e
  }

  /** left・top・bottom は、窓を出す所（ボタンやカーソル）の画面上の位置. onClose は、選ばずに閉じたとき. */
  def open(files: Future[List[AttachmentDto]], left: Double, top: Double, bottom: Double, onClose: () => Unit)(
    pick: AttachmentDto => Unit): Unit = {
    val box = el[dom.HTMLElement]("div", "sk-mention-box sk-files")
    val input = el[dom.HTMLInputElement]("input", "")
    val list = el[dom.HTMLElement]("div", "sk-files-list")
    input.`type` = "search"
    input.placeholder = "ファイル名で絞る"
    input.setAttribute("aria-label", "ファイル名で絞る")
    box.appendChild(input)
    box.appendChild(list)
    var all: Option[List[AttachmentDto]] = None
    var selected = 0

    lazy val outside: js.Function1[dom.Event, Unit] =
      e => if (!box.contains(e.target.asInstanceOf[dom.Node])) close()
    def close(): Unit = {
      dom.document.removeEventListener("mousedown", outside, true)
      box.remove()
    }
    def choose(a: AttachmentDto): Unit = { close(); pick(a) }

    def shown: List[AttachmentDto] = {
      val q = sbirds.shared.TextFold(input.value.trim)
      all.getOrElse(Nil).filter(a => q.isEmpty || sbirds.shared.TextFold(a.fileName).contains(q))
    }
    def message(t: String): Unit = { list.innerHTML = ""; list.appendChild(el("div", "sk-mention-empty", t)) }
    def row(a: AttachmentDto, on: Boolean): dom.HTMLElement = {
      val b = el[dom.HTMLButtonElement]("button", "sk-mention-item sk-file" + (if (on) " selected" else ""))
      b.`type` = "button"
      if (a.contentType.startsWith("image/")) {
        val img = el[dom.HTMLImageElement]("img", "")
        img.src = a.url
        img.alt = ""
        img.asInstanceOf[js.Dynamic].loading = "lazy"
        b.appendChild(img)
      } else b.appendChild(el("span", "sk-file-icon", "📄"))
      val text = el[dom.HTMLElement]("span", "sk-file-text")
      text.appendChild(el("span", "sk-file-name", a.fileName))
      text.appendChild(el(
        "span",
        "sk-file-note",
        List(
          sbirds.shared.Bytes.format(a.size),
          Fmt.dateTime(a.createdAt),
          a.createdBy.fold("")(_.name)
        ).filter(_.nonEmpty).mkString(" ・ ")
      ))
      if (a.internal) text.appendChild(el("span", "sk-file-note", "🔒 内部（公開のコメントで送ると、相手にも見えます）"))
      b.appendChild(text)
      b.addEventListener("click", (_: dom.Event) => choose(a))
      b
    }
    def draw(): Unit = all.foreach { fs =>
      if (fs.isEmpty) message("添付済みのファイルはありません")
      else if (shown.isEmpty) message("該当するファイルがありません")
      else {
        list.innerHTML = ""
        shown.zipWithIndex.foreach((a, i) => list.appendChild(row(a, i == selected)))
        Option(list.querySelector(".selected")).foreach(
          _.asInstanceOf[js.Dynamic].scrollIntoView(js.Dynamic.literal(block = "nearest"))
        )
      }
    }

    input.addEventListener("input", (_: dom.Event) => { selected = 0; draw() })
    box.addEventListener(
      "keydown",
      (e: dom.KeyboardEvent) =>
        if (!e.composing) {
          val n = math.max(shown.size, 1)
          def take(f: => Unit): Unit = { e.preventDefault(); e.stopPropagation(); f }
          e.key match {
            case "ArrowDown" => take { selected = (selected + 1) % n; draw() }
            case "ArrowUp" => take { selected = (selected + n - 1) % n; draw() }
            case "Enter" if e.target == input => take(shown.lift(selected).foreach(choose))
            case "Escape" => take { close(); onClose() }
            case _ => ()
          }
        }
    )

    message("読み込み中…")
    dom.document.body.appendChild(box)
    // 画面の右にはみ出さないようにし、下に入りきらなければ上に出す
    val r = box.getBoundingClientRect()
    val width = dom.document.documentElement.clientWidth
    box.style.left = s"${dom.window.scrollX + math.max(8, math.min(left, width - r.width - 8))}px"
    val above = bottom + MaxHeight > dom.window.innerHeight && top > MaxHeight
    box.style.top = s"${dom.window.scrollY + (if (above) top - 4 else bottom + 4)}px"
    if (above) box.style.transform = "translateY(-100%)"
    dom.document.addEventListener("mousedown", outside, true)
    input.focus(new dom.FocusOptions { preventScroll = true })
    files.onComplete {
      case Success(fs) => all = Some(fs.sortBy(-_.createdAt.toEpochMilli)); draw()
      case Failure(e) => message(s"読み込めませんでした: ${e.getMessage}")
    }
  }

}
