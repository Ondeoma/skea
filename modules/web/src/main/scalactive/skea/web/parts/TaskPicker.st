<script lang="scala">
import skea.web.*
import skea.shared.*

import java.util.UUID
import scala.concurrent.Future
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js
import org.scalajs.dom

// 課題を選ぶ欄（リンク・親・先行タスク）. 選ぶと、タスクID を bind に入れて onChange に渡す.
// 開いたときは最近開いた課題と、このプロジェクトで最近動いた課題を出し、打つとタイトル・タスクID・URL で探す（見られる課題だけ）.
// exclude は候補に出さないタスクID（自分自身・リンク済みなど）.
case class Props(projectId: UUID,
                 projectKey: String,
                 bind: Option[RV[String]] = None,
                 onChange: String => Unit = _ => (),
                 exclude: () => List[String] = () => Nil,
                 placeholder: String = "課題を検索（タイトル・タスクID）",
                 small: Boolean = false,
                 keep: Boolean = true,
                 autofocus: Boolean = false)

case class State(opts: RV[List[Opt]] = RV(Nil),
                 // 選んだもの（候補が変わっても、欄にタイトルを出し続ける）
                 picked: RV[Option[Opt]] = RV(None),
                 seq: RV[Int] = RV(0),
                 root: ElementRef[dom.HTMLElement] = ElementRef())

def initState() = State()

def mounted(s: State, props: Props): Unit =
  // ボタンを押して出したとき、そのクリックが「欄の外を押した」と扱われて候補が閉じないように、クリックが終わってから開く
  if (props.autofocus) js.timers.setTimeout(0)(s.root.foreach(el => Option(el.querySelector("input")).foreach(_.asInstanceOf[dom.HTMLElement].focus())))

private val Max = 20

private def toOpt(recent: Set[String])(t: TaskLookupDto): Opt =
  Opt(t.currentKey, s"${t.currentKey} ${t.title}", icon = TaskType.icon(t.taskType),
    hint = if (recent(t.key)) s"最近・${t.status.name}" else t.status.name)

/** 打った文字が指すタスクID（SKEA-12・タスクの URL・このプロジェクトの番号だけ）. */
private def direct(props: Props, q: String): Option[String] =
  if (q.matches("[0-9]{1,9}")) Some(s"${props.projectKey}-$q")
  else if (q.matches("(?i)[a-z][a-z0-9]*-[0-9]{1,9}")) Some(q.toUpperCase)
  else if (q.contains("/")) TaskLinks.ofHref(q)
  else None

private def search(q: String, pid: Option[UUID]): Future[List[String]] =
  Api.search(q, pid, limit = Max).map(_.hits.map(_.task.key)).recover { case _ => Nil }

def query(s: State, props: Props, text: String): Unit = {
  val q = text.trim
  s.seq := s.seq.v + 1
  val seq = s.seq.v
  val key = direct(props, q)
  // 結果が届くまでは、今の候補を絞って出す（届く前に Enter を押しても、打った文字に合わない課題は選ばない）
  if (q.nonEmpty) {
    val now = s.opts.v.filter(o => sbirds.shared.TextFold.contains(o.label, q))
    s.opts := (key.filterNot(k => now.exists(_.value == k)).map(k => Opt(k, k)).toList ++ now).filterNot(o => props.exclude().contains(o.value))
  }
  js.timers.setTimeout(if (q.isEmpty) 0 else 180) {
    if (s.seq.v == seq) find(props, q, key).foreach(os => if (s.seq.v == seq) s.opts := os)
  }
}

private def find(props: Props, q: String, key: Option[String]): Future[List[Opt]] = {
  val recent = RecentTasks.keys
  val mine = s"${props.projectKey}-"
  val found =
    if (q.isEmpty) search("is:open order:-updated", Some(props.projectId))
    // このプロジェクトのものを先に出す
    else search(q, None).map(ks => { val (a, b) = ks.partition(_.startsWith(mine)); a ++ b })
  for {
    keys <- found
    ts <- TaskLinks.lookup((key.toList ++ recent ++ keys).distinct)
  } yield {
    val hidden = props.exclude().toSet
    val hits = (key.toList ++ keys).toSet
    ts.filter(t => !hidden(t.currentKey) && (q.isEmpty || hits(t.key) || sbirds.shared.TextFold.contains(t.title, q)))
      .distinctBy(_.currentKey).take(Max).map(toOpt(recent.toSet))
  }
}

/** 候補と、選んだもの（候補に無いときだけ後ろに足す）. */
def options(s: State) = computed { s.opts.v ++ s.picked.v.filterNot(p => s.opts.v.exists(_.value == p.value)).toList }

def choose(s: State, props: Props, v: String): Unit = {
  s.picked := (if (props.keep) options(s).v.find(_.value == v) else None)
  props.onChange(v)
}
</script>

<template>
  <div ref="s.root" class="task-picker">
    <Combo :live="Some(options(s))" :bind="props.bind" :filter="false" :keep="props.keep" :small="props.small" :placeholder="props.placeholder"
      :onQuery="q => query(s, props, q)" :onChange="v => choose(s, props, v)" />
  </div>
</template>

<style scoped>
.task-picker { min-width: 0; flex: 1 1 14rem; }
@media (max-width: 640px) { .task-picker { flex-basis: 100%; } }
</style>
