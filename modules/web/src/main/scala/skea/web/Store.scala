package skea.web

import io.github.ondeoma.scalactive.components.ComponentManager.*
import org.scalajs.dom
import skea.shared.*

import java.util.UUID
import scala.concurrent.Future
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js

/** 画面全体で共有する状態と、変更の自動同期（SSE で知らせを受けて取りに行く. つながらないときは15秒ごと）. */
object Store {

  val me: RV[Option[MeDto]] = RV(None)
  val config: RV[Option[ClientConfigDto]] = RV(None)
  val projects: RV[List[ProjectDto]] = RV(Nil)

  /** ヘルプデスクの窓口（"ユーザ"かエージェントとして参加しているもの）. */
  val helpProjects: RV[List[HelpPortalDto]] = RV(Nil)

  /** "ユーザ"（問い合わせする側）として参加している窓口. */
  def requesterPortals = helpProjects.mapC(_.filter(_.role.contains(Roles.Requester)))

  /** "ユーザ"としてだけ参加している窓口（エージェントのプロジェクトに無いもの）. */
  def portalOnly = computed {
    val mine = projects.v.map(_.key).toSet
    requesterPortals.v.filterNot(p => mine(p.key))
  }

  /** プロジェクトの選択肢（エージェントのプロジェクトと、"ユーザ"としてだけ参加している窓口. 窓口は右に「問い合わせ」）. */
  def projectChoices = computed {
    projects.v.map(p => Opt(p.key, p.key + " " + p.name)) ++
      portalOnly.v.map(p => Opt(p.key, p.key + " " + p.name, icon = "📨", hint = "問い合わせ"))
  }

  /** 問い合わせする"ユーザ"としてだけ参加している（簡素な画面にする）. */
  val helpOnly: RV[Boolean] = RV(false)

  /** 窓口の画面の表示を取り直すきっかけ（自分への通知が届いたとき）. */
  val helpTick: RV[Int] = RV(0)
  val unread: RV[UnreadDto] = RV(UnreadDto(0, 0))

  /** 表示中のプロジェクトの設定（ステータス・ラベル・スプリント・メンバーなど）. */
  val meta: RV[Option[ProjectMetaDto]] = RV(None)

  /** 表示中のプロジェクトに変更があるたびに増える. 各画面はこれを監視して表示を取り直す. */
  val tick: RV[Int] = RV(0)

  /** タスクの作成ダイアログ（開いているときは作成先のプロジェクトと親タスク）. */
  val createDialog: RV[Option[(UUID, Option[UUID])]] = RV(None)

  /** 別のプロジェクトへ移すダイアログ（開いているときは移すタスク）. */
  val transfer: RV[Option[TransferReq]] = RV(None)

  private var since: Long = 0L

  /** 最後に開こうとしたプロジェクトのキー. */
  private var opening = ""
  private var audienceCache: Map[UUID, List[UserBrief]] = Map.empty
  private var groupCache: Map[UUID, List[MentionGroupDto]] = Map.empty

  def myId: Option[UUID] = me.v.map(_.id)

  /** 表示中のプロジェクトの ID（プロジェクトの画面の中でだけ使う）. */
  def pid: UUID = meta.v.get.project.id

  /** 表示中のプロジェクトを編集できるか・管理できるか. */
  def canEdit = meta.mapC(_.exists(m => Roles.rank(m.project.role) >= 2))
  def isProjectAdmin = meta.mapC(_.exists(_.project.role == Roles.Admin))

  /** 表示中のプロジェクトがヘルプデスクか（スプリントは自動で管理し、バックログを持たない）. */
  def helpdesk = meta.mapC(_.exists(_.project.helpdesk))

  /** スプリントを自動で管理するヘルプデスク（バックログ・スプリントの操作を出さない）. */
  def fixedSprint = meta.mapC(_.exists(_.project.fixedSprint))

  /** システム管理者か. */
  def isAdmin = me.mapC(_.exists(_.isAdmin))

  /** 取得が止まっているリポジトリ連携（システム管理者だけが読む. 画面の上の帯に出す）. */
  val scmAlerts: RV[List[ScmAlertDto]] = RV(Nil)
  private var scmAlertsAt = 0.0

  // ---------------------------------------------------------------- 読み込み

  /** 止まっている連携を読み直す（失敗しても、帯は前のまま）. */
  def loadScmAlerts(): Unit = if (me.v.exists(_.isAdmin)) {
    scmAlertsAt = js.Date.now()
    Api.get[List[ScmAlertDto]]("/api/admin/scm/alerts").foreach(as => if (as != scmAlerts.v) scmAlerts := as)
  }

  def loadProjects(): Future[List[ProjectDto]] = Api.projects().map { ps => projects := ps; ps }

  /** プロジェクトと窓口を読み、"ユーザ"としてだけ参加しているかを決める. */
  def loadAll(): Future[Boolean] =
    loadProjects().zip(Api.helpProjects().recover(_ => Nil)).map {
      (ps, hs) =>
        helpProjects := hs
        helpOnly := ps.isEmpty && hs.nonEmpty && !me.v.exists(_.isAdmin)
        helpOnly.v
    }

  /** 通知などからタスクを開くときの画面（エージェントならタスクの画面、"ユーザ"なら窓口の画面）. */
  def taskLink(projectKey: Option[String], key: String, commentId: Option[UUID] = None): String = {
    val agent = projectKey.forall(pk => projects.v.exists(_.key == pk))
    (if (agent) s"/tasks/$key" else s"/help/t/$key") + commentId.fold("")(c => s"#comment-$c")
  }

  /** プロジェクトを表示する（設定を読み、変更の監視を始める）. */
  def openProject(key: String): Future[ProjectMetaDto] = {
    opening = key
    meta.v.filter(_.project.key == key) match {
      case Some(m) => Future.successful(m)
      case None =>
        Api.projectByKey(key).flatMap(p => Api.meta(p.id)).map { m =>
          // 読んでいる間に別のプロジェクトを開いていたら、表示は替えない
          if (opening == key) {
            meta := Some(m)
            since = m.latestEventId
            connect()
          }
          m
        }
    }
  }

  /** 設定を読み直す（ステータスやスプリントを変えたとき）. */
  def reloadMeta(): Future[Unit] = meta.v match {
    case Some(m) => Api.meta(m.project.id).map(x => meta := Some(x))
    case None => Future.successful(())
  }

  /** 自分の情報を読み直す（アイコンを変えたときなど. メンバーの一覧の控えも捨てる）. */
  def reloadMe(): Unit = {
    audienceCache = Map.empty
    Api.me().foreach(m => me := Some(m))
    reloadMeta()
  }

  /** まとめてメンションできるグループ・役割. */
  def mentionGroups(pid: UUID): Future[List[MentionGroupDto]] =
    groupCache.get(pid) match {
      case Some(a) => Future.successful(a)
      case None => Api.get[List[MentionGroupDto]](s"/api/projects/$pid/mention-groups").map { a =>
          groupCache = groupCache.updated(pid, a); a
        }
    }

  def audience(pid: UUID): Future[List[UserBrief]] =
    audienceCache.get(pid) match {
      case Some(a) => Future.successful(a)
      case None => Api.audience(pid).map { a => audienceCache = audienceCache.updated(pid, a); a }
    }

  // ---------------------------------------------------------------- 自動同期

  /** 「山田 さんが SKEA-1 を作成しました」. */
  def describe(e: EventDto): String = s"${actorName(e)} さんが ${EventText.describe(e.kind, e.detail, e.taskKey)}"

  def actorName(e: EventDto): String =
    e.actor.map(_.name).getOrElse(if (e.via == "scm") e.detail.hcursor.get[String]("author").getOrElse("リポジトリ")
    else "skea")

  /** 変更を確認する. 自分以外（または自動化・API）の変更はトーストで知らせる. */
  def poll(): Unit = if (me.v.isDefined) {
    lastPoll = js.Date.now()
    meta.v.foreach { m =>
      Api.changes(m.project.id, since).foreach { c =>
        if (c.events.nonEmpty) {
          since = c.latest
          val notable = c.events.filterNot(e =>
            e.kind == "task.ranked" || e.kind == "comment.reacted" ||
              e.kind == EventKind.TaskUpdated && c.events.exists(x =>
                x.kind == EventKind.StatusChanged && x.taskId == e.taskId
              )
          )
          val others = notable.filterNot(e => e.actor.map(_.id) == myId && e.via == "web")
          others.takeRight(3).foreach(e => Toasts.show(describe(e), e.taskKey.map(k => s"/tasks/$k")))
          if (c.events.exists(e => e.kind.startsWith("sprint.") || e.kind.startsWith("project."))) reloadMeta()
          tick := tick.v + 1
        }
      }
    }
    // 取り込みは 5 分ごとなので、それより細かくは確かめない
    if (js.Date.now() - scmAlertsAt > 300000) loadScmAlerts()
    Api.unread().foreach { u =>
      if (u != unread.v) { unread := u; helpTick := helpTick.v + 1 }; sbirds.web.Badge.set(u.unread)
    }
  }

  /** 自分の操作の直後（他の画面の表示も取り直す）. */
  def changed(): Unit = dom.window.setTimeout(() => poll(), 300)

  // ---------------------------------------------------------------- 即時の反映（SSE）

  private var stream: Option[dom.EventSource] = None
  private var streamFor: Option[UUID] = None
  private var pending: Option[Int] = None
  private var lastPoll = 0.0

  /** 知らせが続けて届いてもまとめて1回だけ取りに行く. */
  private def soon(): Unit =
    if (pending.isEmpty) pending = Some(dom.window.setTimeout(() => { pending = None; poll() }, 250))

  private def live: Boolean = stream.exists(_.readyState == dom.EventSource.OPEN)

  /** 表示中のプロジェクトの変更と、自分への通知の知らせを受ける（プロジェクトが変わったらつなぎ直す）. */
  def connect(): Unit = if (me.v.isDefined) {
    val pid = meta.v.map(_.project.id)
    if (stream.isEmpty || streamFor != pid) {
      stream.foreach(_.close())
      val es = new dom.EventSource("/api/stream" + pid.fold("")(p => s"?projectId=$p"))
      es.addEventListener("change", (_: dom.MessageEvent) => soon())
      es.addEventListener("notify", (_: dom.MessageEvent) => soon())
      stream = Some(es)
      streamFor = pid
    }
  }

  def startSync(): Unit = {
    // SSE でつながっている間は、念のため60秒ごとにだけ確認する
    dom.window.setInterval(
      () =>
        if (dom.document.visibilityState.toString == "visible" && (!live || js.Date.now() - lastPoll > 60000)) poll(),
      15000
    )
    dom.document.addEventListener(
      "visibilitychange",
      (_: dom.Event) => if (dom.document.visibilityState.toString == "visible") poll()
    )
  }

}

/** 表示の補助. */
object Fmt {

  // 日時の表示（2026/11/15 09:30・「3分前」）は sbirds-lib
  export sbirds.web.Dates.{ago, dateTime}

  /** 2026-11-15 → 11/15(日). */
  def day(d: String): String = {
    val dt = new js.Date(d + "T00:00:00")
    val w = "日月火水木金土".charAt(dt.getDay().toInt)
    s"${dt.getMonth().toInt + 1}/${dt.getDate().toInt}($w)"
  }

  def today(): String = isoDate(new js.Date())

  /** 今の時刻（13:05）. */
  def clock(): String = { val d = new js.Date(); f"${d.getHours().toInt}%02d:${d.getMinutes().toInt}%02d" }

  def isoDate(d: js.Date): String =
    f"${d.getFullYear().toInt}%04d-${d.getMonth().toInt + 1}%02d-${d.getDate().toInt}%02d"

  def addDays(d: String, n: Int): String = {
    val dt = new js.Date(d + "T00:00:00")
    dt.setDate(dt.getDate() + n)
    isoDate(dt)
  }

  /** 日時のフィールドの値（2026-12-11T14:30:00+09:00）→ 入力欄（datetime-local）の値（この端末の時刻. 2026-12-11T14:30）. */
  def localInput(v: String): String = {
    val d = new js.Date(v)
    if (v.isEmpty || d.getTime().isNaN) "" else f"${isoDate(d)}T${d.getHours().toInt}%02d:${d.getMinutes().toInt}%02d"
  }

  /** 入力欄（datetime-local）の値 → この端末のタイムゾーン付きの値（2026-12-11T14:30:00+09:00. 空なら空）. */
  def fromLocalInput(v: String): String =
    if (v.isEmpty) ""
    else {
      val off = -new js.Date(v).getTimezoneOffset().toInt
      val a = math.abs(off)
      f"${v.take(16)}:00${if (off >= 0) "+" else "-"}${a / 60}%02d:${a % 60}%02d"
    }

  /** 日時のフィールドの表示（この端末の時刻. 2026/12/11 14:30）. 読めなければそのまま. */
  def fieldDateTime(v: String): String = localInput(v) match {
    case "" => v
    case l => l.replace('-', '/').replace('T', ' ')
  }

  /** 外部の URL を href に入れるときの確認（http(s) 以外は無効にする）. */
  def href(u: String): String = skea.shared.Urls.http(u).getOrElse("#")

  /** from から to まで何日か（yyyy-MM-dd. to が前なら負）. */
  def daysBetween(from: String, to: String): Int =
    math.round((new js.Date(to + "T00:00:00").getTime() - new js.Date(from + "T00:00:00").getTime()) / 86400000).toInt

  def isOverdue(due: Option[String], done: Boolean): Boolean = !done && due.exists(_ < today())

  /** ボード・バックログの絞り込み: 件名か課題番号が q を含むか（全角・半角、英字の大小、カタカナ・ひらがなは問わない）. */
  def taskMatches(t: TaskDto, q: String): Boolean =
    sbirds.shared.TextFold.contains(t.title, q) || sbirds.shared.TextFold.contains(t.key, q)

  /** ヘルプデスクの問い合わせの印を出すか（ヘルプデスクのプロジェクトで、窓口から作られたタスク）. */
  def isInquiry(m: Option[ProjectMetaDto], t: TaskDto): Boolean = t.inquiry && m.exists(_.project.helpdesk)

  /** 問い合わせの印の説明（誰からの問い合わせか）. */
  def inquiryTitle(t: TaskDto): String = "問い合わせ" + t.reporter.fold("")(r => s"（${r.name} さんから）")

  def statusName(m: Option[ProjectMetaDto], id: UUID): String =
    m.flatMap(_.statuses.find(_.id == id)).map(_.name).getOrElse("")

  def statusCat(m: Option[ProjectMetaDto], id: UUID): String =
    m.flatMap(_.statuses.find(_.id == id)).map(_.category).getOrElse("")

}

/** ドラッグ中の一覧の行: タスクか、落とす位置の空き（gap）. */
final case class DndRow(task: Option[TaskDto]) {
  def key: String = task.map(_.id.toString).getOrElse("gap")
  def id: String = task.map(_.id.toString).getOrElse("")
}

/**
 * カンバン・バックログのドラッグ＆ドロップ（タスクの移動）.
 * ドラッグ中は元のカードを隠し、落とす位置に空きを入れて、ほかのカードがずれる様子を動きで見せる.
 * 区分（zone）はカンバンならステータス、バックログならスプリント.
 */
object Dnd {

  final case class Drag(id: UUID, zone: String, height: Double)

  val drag: RV[Option[Drag]] = RV(None)

  /** 隠している元のカード（ドラッグの開始の直後に隠す. すぐに隠すとブラウザがドラッグをやめるため）. */
  val hidden: RV[Option[UUID]] = RV(None)

  /** 落とす位置（区分と、その前に入れるタスク. None は末尾）. */
  val target: RV[Option[(String, Option[UUID])]] = RV(None)
  private var droppedAt = 0.0

  def start(t: TaskDto, zone: String, list: List[TaskDto], e: dom.Event): Unit = {
    val de = e.asInstanceOf[dom.DragEvent]
    de.dataTransfer.setData("text/plain", t.key)
    de.dataTransfer.effectAllowed = dom.DataTransferEffectAllowedKind.move
    val h = e.currentTarget.asInstanceOf[dom.HTMLElement].getBoundingClientRect().height
    drag := Some(Drag(t.id, zone, h))
    val next = list.dropWhile(_.id != t.id).drop(1).headOption.map(_.id)
    dom.window.setTimeout(
      () => if (drag.v.exists(_.id == t.id)) Flip.animate { hidden := Some(t.id); target := Some((zone, next)) },
      0
    )
  }

  /** 区分の一覧の行（落とす位置に空きを入れる）. computed の中で呼ぶこと. */
  def rows(zone: String, list: List[TaskDto]): List[DndRow] = {
    val base = list.map(t => DndRow(Some(t)))
    (target.v, hidden.v) match {
      case (Some((z, before)), Some(_)) if z == zone =>
        val i = before.map(b => list.indexWhere(_.id == b)).filter(_ >= 0).getOrElse(list.size)
        base.take(i) ++ List(DndRow(None)) ++ base.drop(i)
      case _ => base
    }
  }

  /** 区分の上を通るとき: ポインタより下にある最初のカードの前を落とす位置にする. */
  def over(zone: String, e: dom.Event): Unit = drag.v.foreach { d =>
    e.preventDefault()
    val y = e.asInstanceOf[dom.DragEvent].clientY
    val cards = e.currentTarget.asInstanceOf[dom.Element].querySelectorAll("[data-task]").toList
      .map(_.asInstanceOf[dom.HTMLElement]).filter(c =>
        c.getAttribute("data-task").nonEmpty && c.getAttribute("data-task") != d.id.toString
      )
    val before = cards.find { c =>
      val r = c.getBoundingClientRect(); r.top + r.height / 2 > y
    }.map(c => UUID.fromString(c.getAttribute("data-task")))
    val nt = Some((zone, before))
    if (target.v != nt && hidden.v.isDefined) Flip.animate(target := nt)
  }

  /** 落としたとき: (タスク, 後ろに来るタスク, 前に来るタスク). list は落とした区分のタスク. */
  def drop(zone: String, list: List[TaskDto], e: dom.Event): Option[(UUID, Option[UUID], Option[UUID])] = {
    e.preventDefault()
    val r = for {
      d <- drag.v
      t <- target.v if t._1 == zone
    } yield {
      val others = list.filterNot(_.id == d.id)
      val i = t._2.map(b => others.indexWhere(_.id == b)).filter(_ >= 0).getOrElse(others.size)
      (d.id, if (i > 0) Some(others(i - 1).id) else None, t._2)
    }
    droppedAt = js.Date.now()
    Flip.animate(end())
    r
  }

  /** ドラッグの終わり（落とさなかったときは元に戻る）. */
  def end(): Unit = { drag := None; hidden := None; target := None }

  /** 落とした直後のクリックは無視する（ドラッグをクリックとして扱わない）. */
  def recentlyDropped: Boolean = js.Date.now() - droppedAt < 400

  def cls(r: DndRow) = r.task match {
    case None => hidden.mapC(_ => "dnd-gap")
    case Some(t) => hidden.mapC(h => if (h.contains(t.id)) "dnd-item dnd-src" else "dnd-item")
  }

  def zoneClass(zone: String, base: String) = target.mapC(t => if (t.exists(_._1 == zone)) s"$base over" else base)

  def gapStyle(r: DndRow): String = if (r.task.isEmpty) s"height: ${drag.v.map(_.height).getOrElse(40.0)}px" else ""

  /** 画面の一覧の中でタスクを動かす（サーバーの応答を待たずに表示を変える）. */
  def reinsert(tasks: List[TaskDto],
               id: UUID,
               after: Option[UUID],
               before: Option[UUID])(update: TaskDto => TaskDto): List[TaskDto] = {
    val moved = tasks.find(_.id == id).map(update)
    val rest = tasks.filterNot(_.id == id)
    val idx = before.map(b => rest.indexWhere(_.id == b)).filter(_ >= 0).getOrElse(after.map(a =>
      rest.indexWhere(_.id == a) + 1
    ).getOrElse(rest.size))
    rest.take(idx) ++ moved.toList ++ rest.drop(idx)
  }

}

/** 一覧の並びが変わるとき、カード（data-task）を元の位置から新しい位置へ滑らかに動かす（FLIP）. */
object Flip {

  private def cards(): Map[String, dom.HTMLElement] =
    dom.document.querySelectorAll("[data-task]").toList.map(_.asInstanceOf[dom.HTMLElement])
      .filter(_.getAttribute("data-task").nonEmpty).map(e => e.getAttribute("data-task") -> e).toMap

  def animate(change: => Unit): Unit = {
    val before = cards().view.mapValues(_.getBoundingClientRect()).toMap
    change
    cards().foreach {
      (k, el) =>
        before.get(k).filter(_.width > 0).foreach { r0 =>
          val r1 = el.getBoundingClientRect()
          val dx = r0.left - r1.left
          val dy = r0.top - r1.top
          if (r1.width > 0 && (math.abs(dx) > 1 || math.abs(dy) > 1))
            el.asInstanceOf[js.Dynamic].animate(
              js.Array(
                js.Dynamic.literal(transform = s"translate(${dx}px, ${dy}px)"),
                js.Dynamic.literal(transform = "none")
              ),
              js.Dynamic.literal(duration = 160, easing = "ease-out")
            )
        }
    }
  }

}

/** この端末だけの表示の設定（localStorage. 使えないときは既定値）. */
object Prefs extends sbirds.web.LocalPrefs("skea")

/**
 * タッチ端末でのドラッグ＆ドロップ（カンバン・バックログ）.
 * HTML のドラッグ＆ドロップはタッチでは動かないため、カードを長押しするとドラッグを始め、指の位置にドラッグのイベント
 * （dragstart / dragover / drop / dragend）を送って、マウスと同じ処理で動かす. 指の下にはカードの複製を出す.
 */
object TouchDnd {

  private val LongPress = 350.0
  private var timer: Option[Int] = None
  private var source: Option[dom.HTMLElement] = None
  private var ghost: Option[dom.HTMLElement] = None
  private var dt: js.Dynamic = null
  private var start = (0.0, 0.0)
  private var last = (0.0, 0.0)
  private var offset = (0.0, 0.0)
  private var scroller: Option[Int] = None
  private var suppressClickUntil = 0.0

  private def drag(kind: String, target: dom.EventTarget, x: Double, y: Double): Unit = {
    val init = js.Dynamic.literal(bubbles = true, cancelable = true, dataTransfer = dt, clientX = x, clientY = y)
    target.dispatchEvent(js.Dynamic.newInstance(js.Dynamic.global.DragEvent)(kind, init).asInstanceOf[dom.Event])
  }

  private def under(x: Double, y: Double): Option[dom.Element] = Option(dom.document.elementFromPoint(x, y))

  private def cancelTimer(): Unit = { timer.foreach(dom.window.clearTimeout); timer = None }

  private def begin(el: dom.HTMLElement): Unit = {
    dt = js.Dynamic.newInstance(js.Dynamic.global.DataTransfer)()
    val r = el.getBoundingClientRect()
    offset = (start._1 - r.left, start._2 - r.top)
    val g = el.cloneNode(true).asInstanceOf[dom.HTMLElement]
    g.classList.add("touch-ghost")
    g.style.width = s"${r.width}px"
    g.style.left = s"${r.left}px"
    g.style.top = s"${r.top}px"
    dom.document.body.appendChild(g)
    ghost = Some(g)
    source = Some(el)
    drag("dragstart", el, start._1, start._2)
    scala.util.Try(dom.window.navigator.asInstanceOf[js.Dynamic].vibrate(20))
    // 画面の端に近いときは一覧を自動でスクロールする
    scroller = Some(dom.window.setInterval(() => autoScroll(), 30))
  }

  private def autoScroll(): Unit = {
    val (x, y) = last
    val edge = 40.0
    val vx = if (x < edge) -12 else if (x > dom.window.innerWidth - edge) 12 else 0
    val vy = if (y < edge + 50) -12 else if (y > dom.window.innerHeight - edge) 12 else 0
    if (vy != 0) dom.window.scrollBy(0, vy)
    if (vx != 0)
      under(x, y).flatMap(e => Option(e.closest(".board, .cols"))).foreach(b => b.scrollLeft = b.scrollLeft + vx)
  }

  private def finish(drop: Boolean): Unit = {
    cancelTimer()
    scroller.foreach(dom.window.clearInterval); scroller = None
    ghost.foreach(_.remove()); ghost = None
    source.foreach { el =>
      if (drop) under(last._1, last._2).foreach(t => drag("drop", t, last._1, last._2))
      drag("dragend", el, last._1, last._2)
      suppressClickUntil = js.Date.now() + 500
    }
    source = None
  }

  def install(): Unit = {
    dom.document.addEventListener(
      "touchstart",
      (e: dom.TouchEvent) => {
        val card = Option(
          e.target.asInstanceOf[dom.Element].closest("[draggable=\"true\"][data-task]")
        ).map(_.asInstanceOf[dom.HTMLElement])
        card.filter(_ => e.touches.length == 1).foreach { el =>
          val t = e.touches(0)
          start = (t.clientX, t.clientY)
          last = start
          cancelTimer()
          timer = Some(dom.window.setTimeout(() => { timer = None; begin(el) }, LongPress))
        }
      },
      js.Dynamic.literal(passive = true).asInstanceOf[dom.EventListenerOptions]
    )

    dom.document.addEventListener(
      "touchmove",
      (e: dom.TouchEvent) => {
        val t = e.touches(0)
        last = (t.clientX, t.clientY)
        if (source.isDefined) {
          e.preventDefault()
          ghost.foreach { g =>
            g.style.left = s"${t.clientX - offset._1}px"; g.style.top = s"${t.clientY - offset._2}px"
          }
          under(t.clientX, t.clientY).foreach(el => drag("dragover", el, t.clientX, t.clientY))
        } else if (math.abs(t.clientX - start._1) > 8 || math.abs(t.clientY - start._2) > 8) cancelTimer() // スクロールしている
      },
      js.Dynamic.literal(passive = false).asInstanceOf[dom.EventListenerOptions]
    )

    dom.document.addEventListener("touchend", (_: dom.TouchEvent) => finish(drop = true))
    dom.document.addEventListener("touchcancel", (_: dom.TouchEvent) => finish(drop = false))
    // 長押しで出るメニューと、ドラッグの直後のクリックを止める
    dom.document.addEventListener(
      "contextmenu",
      (e: dom.Event) => if (source.isDefined || timer.isDefined) e.preventDefault()
    )
    dom.document.addEventListener(
      "click",
      (e: dom.Event) => if (js.Date.now() < suppressClickUntil) { e.preventDefault(); e.stopPropagation() },
      true
    )
  }

}

/** 画面の色（自動 = OS の設定、ライト、ダーク）. この端末に記憶する. */
object Theme extends sbirds.web.ThemeSwitch(Prefs)

/** オートコンプリート（parts/Combo.st）の skea の選択肢. */
object Opts {
  def users(us: List[UserBrief]): List[Opt] = Opt.people(us.map(person))
  def statuses(ss: List[StatusDto]): List[Opt] = ss.map(s => Opt(s.id.toString, s.name, color = s.color))
  val priorities: List[Opt] = Priority.all.map(p => Opt(p, Priority.label(p), Priority.icon(p)))
  val types: List[Opt] = TaskType.all.map(t => Opt(t, TaskType.label(t), TaskType.icon(t)))
}

/** 別のプロジェクトへ移すタスクと、移した後にすること（移した後のタスクを渡す）. */
final case class TransferReq(task: TaskDto, onDone: TaskDto => Unit)

/** カスタム絵文字（リアクション用. sbirds-lib の CustomEmojis）. */
object Emojis {
  export sbirds.web.CustomEmojis.{custom, image, load}
}
