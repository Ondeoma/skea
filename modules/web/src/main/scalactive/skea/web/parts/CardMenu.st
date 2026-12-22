<script lang="scala">
import skea.web.*
import skea.shared.*

// カードの「⋯」ボタン（押すとメニューを開く. 本体は CardMenuHost）
case class Props(task: TaskDto,
                 editable: Boolean = true,
                 onChanged: Unit => Unit = _ => (),
                 reorder: Option[Boolean => Unit] = None)

def btnClass(props: Props) = CardMenus.isOpen(props.task.id).mapC(o => if (o) "cm-btn open" else "cm-btn")
def stop(e: org.scalajs.dom.Event): Unit = e.stopPropagation()
</script>

<template>
  <button type="button" :class="btnClass(props)" draggable="false" title="メニュー（移動・ステータス・ラベルなど）"
    @click="CardMenus.toggle(props.task, props.editable, props.onChanged, props.reorder, event)" @mousedown="stop(event)">⋯</button>
</template>

<style scoped>
.cm-btn { all: unset; cursor: pointer; padding: 0 .35rem; border-radius: 5px; line-height: 1.3; font-size: .95rem; color: var(--muted); }
.cm-btn:hover, .cm-btn.open { background: var(--hover); color: var(--fg); }
.cm-btn:focus-visible { outline: 2px solid var(--accent); }
</style>
