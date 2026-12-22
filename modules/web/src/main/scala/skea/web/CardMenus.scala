package skea.web

import io.github.ondeoma.scalactive.components.ComponentManager.*
import org.scalajs.dom
import skea.shared.TaskDto

/**
 * カードの「⋯」メニューの開いているもの（本体は parts/CardMenuHost で 1 つだけ描く.
 * カードの中に描くと、ボードを読み直してカードが描き直されたときに閉じてしまうため）.
 * pos はメニューの位置（style）, onChanged は変えた後に画面を読み直す関数,
 * reorder は列の中で一番上（true）・一番下（false）へ動かす関数（画面ごとに列が違うので、画面が渡す. 無ければ出さない）.
 */
final case class CardMenuReq(task: TaskDto,
                             editable: Boolean,
                             onChanged: Unit => Unit,
                             pos: String,
                             reorder: Option[Boolean => Unit] = None)

object CardMenus {
  val current: RV[Option[CardMenuReq]] = RV(None)

  /** ボタンの下（下に場所がなければ上）に開く. 同じタスクで開いていれば閉じる. */
  def toggle(task: TaskDto,
             editable: Boolean,
             onChanged: Unit => Unit,
             reorder: Option[Boolean => Unit],
             e: dom.Event): Unit = {
    e.stopPropagation(); e.preventDefault()
    if (current.v.exists(_.task.id == task.id)) current := None
    else {
      val pos = Option(e.currentTarget).collect { case b: dom.Element => b.getBoundingClientRect() }.fold("") { r =>
        val w = 240.0
        val left = (r.right - w).max(8).min(dom.window.innerWidth - w - 8)
        if (dom.window.innerHeight - r.bottom < 320) s"left:${left}px; bottom:${dom.window.innerHeight - r.top + 4}px"
        else s"left:${left}px; top:${r.bottom + 4}px"
      }
      current := Some(CardMenuReq(task, editable, onChanged, pos, reorder))
    }
  }

  def isOpen(id: java.util.UUID) = current.mapC(_.exists(_.task.id == id))
}
