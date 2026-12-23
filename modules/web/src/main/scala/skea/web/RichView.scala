package skea.web

import io.github.ondeoma.scalactive.components.ComponentManager.Directive
import org.scalajs.dom
import skea.shared.LinkServiceDto

import scala.concurrent.Future
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

/**
 * v-html で描いた HTML（.rich）の後処理: コードブロックの色付けと、連携したサービスのリンクの名前（sbirds-lib の Rich）、
 * タスクID・タスクの URL のリンク（TaskLinks）.
 * `<div class="rich" v-html="html" v-rich="html"></div>` のように付ける. 値は描き直しのきっかけ（v-html と同じ値を渡す）.
 */
val rich: Directive[Any] = new Directive[Any] {
  private val base = sbirds.web.Rich.directive("skeaLowlight", Editor.languageNames)

  override def mounted(el: dom.HTMLElement, v: Any): Unit = { base.mounted(el, v); TaskLinks.scan(el) }

  override def updated(el: dom.HTMLElement, v: Any, old: Any): Unit = { base.updated(el, v, old); TaskLinks.scan(el) }

  override def unmounted(el: dom.HTMLElement): Unit = base.unmounted(el)
}

/** 連携しているサービスを問い合わせて、そのリンクに名前を出し始める. */
def loadLinkTitles(): Future[List[LinkServiceDto]] = {
  val f = Api.get[List[LinkServiceDto]]("/api/integrations/links")
  f.foreach(_.foreach(l => sbirds.web.LinkTitles.start(l.provider, l.url, l.connected)))
  f
}
