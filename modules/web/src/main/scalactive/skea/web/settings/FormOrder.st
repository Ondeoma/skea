<script lang="scala">
import skea.web.*
import skea.web.parts.*
import io.circe.syntax.*
import skea.shared.*

// フォームの並び: タスクの作成フォームと、窓口の新しい問い合わせの項目の順（標準の項目とカスタムフィールドを混ぜて並べる）

def meta = Store.meta.v
def fields = meta.map(_.fields).getOrElse(Nil)
def saved = meta.map(_.layout).getOrElse(FormLayoutDto())

/** 作成フォームの今の並び（ヘルプデスクではスプリントを出さない）. */
def taskItems = Store.meta.mapC(_.map(m =>
  FormLayout.task(m.layout.task, m.fields).filterNot(k => k == "sprint" && m.project.fixedSprint)
).getOrElse(Nil))

/** 窓口の新しい問い合わせの今の並び（窓口のフォームに出すフィールドだけ）. */
def helpItems = Store.meta.mapC(_.map(m => FormLayout.help(m.layout.help, m.fields.filter(_.helpForm), m.layout.helpExtras)).getOrElse(Nil))

/** 窓口のフォームにも出す標準の項目（優先度・期日）を切り替える. */
def extraOn(k: String) = Store.meta.mapC(_.exists(_.layout.helpExtras.contains(k)))
def setExtra(k: String, on: Boolean): Unit = {
  val cur = saved.helpExtras.filterNot(_ == k)
  store(saved.copy(helpExtras = FormLayout.helpOptional.filter(x => if (x == k) on else cur.contains(x))))
}

def label(k: String, help: Boolean): String = FormLayout.label(k, fields, help)

def store(l: FormLayoutDto): Unit =
  Toasts.report(Api.putUnit(s"/api/projects/${Store.pid}/form-layout", l.asJson))(_ => Store.reloadMeta())

/** i 番目を d だけ動かす（並びは全項目で保存する）. */
def moved(l: List[String], i: Int, d: Int): Option[List[String]] =
  Option.when(i + d >= 0 && i + d < l.size)(l.updated(i, l(i + d)).updated(i + d, l(i)))

/** 作成フォームの並びは、隠しているスプリントも元の位置に残して保存する. */
def moveTask(i: Int, d: Int): Unit = meta.foreach { m =>
  val all = FormLayout.task(m.layout.task, m.fields)
  val shown = taskItems.v
  moved(shown, i, d).foreach { re =>
    val full = if (all.size == shown.size) re else all.indexOf("sprint") match {
      case -1 => re
      case j => re.patch(math.min(j, re.size), List("sprint"), 0)
    }
    store(saved.copy(task = full))
  }
}

def moveHelp(i: Int, d: Int): Unit = moved(helpItems.v, i, d).foreach(re => store(saved.copy(help = re)))

def reset(help: Boolean): Unit =
  Dialog.confirm(if (help) "窓口の新しい問い合わせの並びを、既定に戻しますか？" else "作成フォームの並びを、既定に戻しますか？") {
    store(if (help) saved.copy(help = Nil) else saved.copy(task = Nil))
  }

def isMore(k: String): Boolean = k == FormLayout.More
</script>

<template>
  <section>
    <h2>フォームの並び</h2>
    <p class="muted small">項目を ↑ ↓ で動かすと、すぐに保存します。カスタムフィールドを新しく作ると、末尾に足されます。</p>

    <div class="row"><h3>タスクの作成フォーム</h3><span class="grow"></span>
      <button v-if="Store.isProjectAdmin" class="ghost small" @click="reset(false)">既定に戻す</button></div>
    <p class="muted small">「ここから下は『▸ 詳細』で畳む」より下の項目は、作成フォームで「▸ 詳細」を開くまで隠れます。</p>
    <ol class="order">
      <li v-for="ki in taskItems.mapC(_.zipWithIndex)" :key="ki._1" :class='if (isMore(ki._1)) "row more" else "row"'>
        <span class="grow">{{ label(ki._1, false) }}</span>
        <template v-if="Store.isProjectAdmin">
          <button class="ghost small" @click="moveTask(ki._2, -1)">↑</button><button class="ghost small" @click="moveTask(ki._2, 1)">↓</button>
        </template>
      </li>
    </ol>

    <template v-if="Store.helpdesk">
      <div class="row"><h3>窓口の新しい問い合わせ</h3><span class="grow"></span>
        <button v-if="Store.isProjectAdmin" class="ghost small" @click="reset(true)">既定に戻す</button></div>
      <p class="muted small">カスタムフィールドは「窓口のフォームに出す」にしたものだけが出ます。</p>
      <div class="extras">
        <span class="small">標準の項目も出す:</span>
        <label v-for="k in FormLayout.helpOptional" :key="k" class="small check">
          <input type="checkbox" :checked="extraOn(k)" :disabled="!Store.isProjectAdmin.v" @change="setExtra(k, Dom.checked(event))"> {{ label(k, true) }}
        </label>
      </div>
      <ol class="order">
        <li v-for="ki in helpItems.mapC(_.zipWithIndex)" :key="ki._1" class="row">
          <span class="grow">{{ label(ki._1, true) }}</span>
          <template v-if="Store.isProjectAdmin">
            <button class="ghost small" @click="moveHelp(ki._2, -1)">↑</button><button class="ghost small" @click="moveHelp(ki._2, 1)">↓</button>
          </template>
        </li>
      </ol>
    </template>
  </section>
</template>

<style scoped>
.order { list-style: decimal; padding-left: 1.6rem; margin: .4rem 0 1.2rem; }
.order li { padding: .25rem 0; border-bottom: 1px solid var(--line); }
.order li.more { color: var(--muted); }
h3 { margin: 1rem 0 .2rem; }
.extras { display: flex; flex-wrap: wrap; gap: .3rem 1rem; align-items: center; margin: .3rem 0 .2rem; }
.check { display: inline-flex; align-items: center; gap: .3rem; cursor: pointer; }
</style>
