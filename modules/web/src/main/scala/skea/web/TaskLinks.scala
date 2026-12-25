package skea.web

import io.github.ondeoma.scalactive.routes.Router
import org.scalajs.dom
import skea.shared.*

import scala.collection.mutable
import scala.concurrent.Future
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js
import scala.scalajs.js.timers.setTimeout

/**
 * 本文（.rich）に書かれたタスクID（SKEA-12）と、このサーバーのタスクの URL を、種類・タイトル・ステータスの付いたリンクに置き換える.
 * 保存した本文は変えず、表示のときに引く（ステータスは今のもの. 無いタスクと、見る人が見られないタスクは書いたまま残る）.
 */
object TaskLinks {

  /** 引いた結果を覚えておく時間（ミリ秒）. */
  private val Ttl = 30000.0

  /** 1 回に問い合わせる数（API の上限）. */
  private val Batch = 100

  /** 中の文字を置き換えない要素. */
  private val Skip = "a, code, pre, button, textarea, .mention, .ext-title, [contenteditable=\"true\"]"

  private val cache = mutable.Map.empty[String, (Double, Option[TaskLookupDto])] // タスクID -> (期限, 無ければ None)
  private var waiting = List.empty[dom.Element]

  /** root の中のタスクを引いて置き換える（続けて描いたコメントなどは、まとめて引く）. */
  def scan(root: dom.Element): Unit =
    if (root.closest("[contenteditable=\"true\"]") == null) {
      val keys = keysIn(root)
      if (keys.nonEmpty) {
        if (missing(keys).isEmpty) render(root)
        else {
          if (waiting.isEmpty) setTimeout(30)(flush())
          waiting = root :: waiting
        }
      }
    }

  private def missing(keys: List[String]): List[String] = {
    val now = js.Date.now()
    keys.distinct.filterNot(k => cache.get(k).exists(_._1 > now))
  }

  private def flush(): Unit = {
    val roots = waiting.filter(_.isConnected)
    waiting = Nil
    fetch(roots.flatMap(keysIn)).foreach(_ => roots.filter(_.isConnected).foreach(render))
  }

  /** まだ引いていないものを引いて覚える. 引けなかったときは書いたまま残す（次に描いたときにもう一度引く）. */
  private def fetch(keys: List[String]): Future[Unit] =
    Future.traverse(missing(keys).grouped(Batch).toList) { ks =>
      Api.lookupTasks(ks).map { ts =>
        val found = ts.map(t => t.key -> t).toMap
        ks.foreach(k => cache(k) = (js.Date.now() + Ttl, found.get(k)))
      }.recover { case _ => () }
    }.map(_ => ())

  /** タスクID のタイトル・種類・状態（keys の順. 無いもの・見られないものは除く）. */
  def lookup(keys: List[String]): Future[List[TaskLookupDto]] = fetch(keys).map(_ => keys.flatMap(task))

  /** 編集中の本文から: 見られるタスクのタスクIDだけを返す. */
  def existing(keys: List[String]): Future[List[String]] = fetch(keys).map(_ => keys.filter(task(_).isDefined))

  /** 編集中の本文に置くリンク（クリックしても移らない）. 引けるまで・引けないときは、タスクIDだけを出す. */
  def inEditor(key: String): dom.HTMLElement = {
    val box = span("task-chip", key)
    def draw(): Unit = task(key).foreach { t =>
      box.textContent = ""
      fill(box, t)
    }
    if (task(key).isDefined) draw() else fetch(List(key)).foreach(_ => draw())
    box
  }

  private val UrlRe = "https?://[!-~]+".r

  /** 入力中の本文で、打ち終わったタスクID とタスクの URL（始まりの位置, 長さ, タスクID）. */
  def typed(text: String): List[(Int, Int, String)] =
    TaskKeyText.typed(text).map((at, key) => (at, key.length, key)) ++
      UrlRe.findAllMatchIn(text).flatMap(m => ofLink(m.matched, m.matched).map(k => (m.start, m.matched.length, k)))

  /** リンクの URL と文字が、同じタスクの URL かタスクIDなら、そのタスクID（コメントへのリンクなど、続きのある URL は除く）. */
  def ofLink(href: String, text: String): Option[String] =
    resolve(href).filter(u => u.search.isEmpty && u.hash.isEmpty).flatMap(keyOf).filter(plainText(_, text))

  private def task(key: String): Option[TaskLookupDto] = cache.get(key).flatMap(_._2)

  private def keysIn(root: dom.Element): List[String] =
    urlLinks(root).map(_._2) ++ texts(root).flatMap(n => TaskKeyText.find(n.data).map(_._2))

  /** タスクの URL のリンク（文字が URL かタスクID のままのもの. 別の文字を付けたリンクは、書いた人の文字を残す）. */
  private def urlLinks(root: dom.Element): List[(dom.HTMLAnchorElement, String, dom.URL)] =
    root.querySelectorAll("a[href]:not(.task-chip)").toList.collect { case a: dom.HTMLAnchorElement => a }.flatMap {
      a =>
        for {
          u <- parse(a.href)
          key <- keyOf(u)
          if plainText(key, a.textContent)
        } yield (a, key, u)
    }

  /** このサーバーのタスクの URL（/tasks/SKEA-12 の形でもよい）のタスクID. */
  def ofHref(href: String): Option[String] = resolve(href).flatMap(keyOf)

  private def resolve(href: String): Option[dom.URL] =
    scala.util.Try(new dom.URL(href, dom.window.location.origin)).toOption

  /** リンクの文字が、URL かタスクID のままか. */
  private def plainText(key: String, text: String): Boolean =
    text.trim.toUpperCase == key || parse(text.trim).flatMap(keyOf).contains(key)

  private def parse(url: String): Option[dom.URL] = scala.util.Try(new dom.URL(url)).toOption

  private def keyOf(u: dom.URL): Option[String] =
    if (u.origin == dom.window.location.origin) TaskKeyText.ofPath(u.pathname) else None

  private def texts(root: dom.Element): List[dom.Text] = {
    val w = dom.document.createTreeWalker(root, dom.NodeFilter.SHOW_TEXT, null, false)
    Iterator.continually(w.nextNode()).takeWhile(_ != null).collect {
      case t: dom.Text if t.parentNode.asInstanceOf[dom.Element].closest(Skip) == null => t
    }.toList
  }

  private def render(root: dom.Element): Unit = {
    urlLinks(root).foreach((a, key, u) =>
      task(key).foreach(t => a.parentNode.replaceChild(chip(t, u.search + u.hash), a))
    )
    texts(root).foreach { n =>
      val text = n.data
      val hits = TaskKeyText.find(text).flatMap((at, key) => task(key).map(t => (at, key.length, t)))
      if (hits.nonEmpty) {
        val f = dom.document.createDocumentFragment()
        def plain(from: Int, to: Int): Unit =
          if (to > from) f.appendChild(dom.document.createTextNode(text.substring(from, to)))
        val end = hits.foldLeft(0) { case (pos, (at, len, t)) =>
          plain(pos, at)
          f.appendChild(chip(t, ""))
          at + len
        }
        plain(end, text.length)
        n.parentNode.replaceChild(f, n)
      }
    }
  }

  /** リンク 1 つ（suffix は URL の ? と # の部分. コメントへのリンクなど）. */
  private def chip(t: TaskLookupDto, suffix: String): dom.HTMLElement = {
    val a = dom.document.createElement("a").asInstanceOf[dom.HTMLAnchorElement]
    val href = s"/tasks/${t.currentKey}$suffix"
    a.className = "task-chip"
    a.href = href
    fill(a, t)
    // ふつうのクリックは画面の中で移る（⌘ などを押したクリックは、ブラウザに任せて別のタブで開く）
    a.addEventListener(
      "click",
      (e: dom.MouseEvent) =>
        if (e.button == 0 && !e.metaKey && !e.ctrlKey && !e.shiftKey && !e.altKey) {
          e.preventDefault()
          Router.go(href)
        }
    )
    a
  }

  private def fill(box: dom.HTMLElement, t: TaskLookupDto): Unit = {
    box.title = s"${TaskType.label(t.taskType)} ${t.currentKey}: ${t.title}（${t.status.name}）"
    box.appendChild(span("i", TaskType.icon(t.taskType)))
    box.appendChild(span("t", s"${t.currentKey}: ${t.title}"))
    box.appendChild(span(s"badge cat-${t.status.category}", t.status.name))
  }

  private def span(cls: String, text: String): dom.HTMLElement = {
    val s = dom.document.createElement("span").asInstanceOf[dom.HTMLElement]
    s.className = cls
    s.textContent = text
    s
  }

}
