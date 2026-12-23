<script lang="scala">
import skea.web.*
import io.circe.Json
import org.scalajs.dom
import skea.shared.AttachmentDto

import java.util.UUID
import scala.concurrent.Future

// リッチテキストエディタ（Tiptap）. onReady でエディタの操作（中身の取得など）を親に渡す.
// files は添付済みのファイルの一覧（渡すと、選んで本文に引用できる）.
case class Props(content: Option[Json] = None,
                 placeholder: String = "",
                 projectId: Option[UUID] = None,
                 taskId: Option[UUID] = None,
                 autofocus: Boolean = false,
                 uploadUrl: Option[String] = None,
                 mentionUrl: Option[String] = None,
                 files: Option[() => Future[List[AttachmentDto]]] = None,
                 emoji: Boolean = false,
                 onReady: EditorHandle => Unit = _ => (),
                 onSubmit: Unit => Unit = _ => (),
                 onChange: Json => Unit = _ => ())

// script はインスタンスで共有される object になるため、エディタはインスタンスごとの State に持つ.
// emoji なら、絵文字のボタン（slot）を、エディタのツールバーの添付のボタンの右（「/」でメニューの前）に移して出す
case class State(el: ElementRef[dom.HTMLElement] = ElementRef(),
                 wrap: ElementRef[dom.HTMLElement] = ElementRef(),
                 slot: ElementRef[dom.HTMLElement] = ElementRef(),
                 handle: RV[Option[EditorHandle]] = RV(None))

def initState() = State()

def mounted(s: State, props: Props): Unit =
  s.el.foreach { el =>
    val h = Editor.create(el, props.content, props.placeholder, props.projectId, props.taskId, () => props.onSubmit(()), props.autofocus, props.onChange,
      props.uploadUrl, props.mentionUrl, props.files)
    s.handle := Some(h)
    s.slot.foreach(sl => Option(el.querySelector(".sk-toolbar")).foreach(tb =>
      tb.insertBefore(sl, tb.querySelector(".sk-tb-hint"))))
    props.onReady(h)
  }

def insert(s: State, e: String): Unit = s.handle.v.foreach(_.insertText(e))

def unmounted(s: State): Unit = {
  // ツールバーに移した絵文字のボタンを元の場所に戻してから、エディタを消す
  s.slot.foreach(sl => s.wrap.foreach(_.appendChild(sl)))
  s.handle.v.foreach(_.destroy())
  s.handle := None
}
</script>

<template>
  <div ref="s.wrap">
    <div ref="s.el"></div>
    <span v-if="props.emoji" ref="s.slot" class="emoji-slot"><EmojiButton :down="true" :onPick="(e: String) => insert(s, e)" /></span>
  </div>
</template>
