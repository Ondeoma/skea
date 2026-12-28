<script lang="scala">
import skea.web.*
import skea.shared.AttachmentDto

// 添付ファイルの一覧（タスクの画面と、窓口の問い合わせの画面）. 見出しを押すと開閉し、タイルとリストを切り替えられる.
// 開閉と見せ方は、この端末で name ごとに覚えておく（open は、まだ開閉していないとき）.
case class Props(items: List[AttachmentDto],
                 name: String,
                 open: Boolean = false,
                 canEdit: Boolean = false,
                 canPublish: Boolean = false,
                 onToggle: AttachmentDto => Unit = _ => (),
                 onRemove: AttachmentDto => Unit = _ => ())

case class State(open: RV[Boolean], view: RV[String])

def initState(props: Props) = State(RV(Prefs.get(s"${props.name}.attOpen", props.open.toString) == "true"), RV(Prefs.get(s"${props.name}.attView", "tile")))

def toggle(s: State, props: Props): Unit = { s.open := !s.open.v; Prefs.set(s"${props.name}.attOpen", s.open.v.toString) }
def setView(s: State, props: Props, v: String): Unit = { s.view := v; Prefs.set(s"${props.name}.attView", v) }
def viewClass(s: State, v: String) = s.view.mapC(x => if (x == v) "ghost small active" else "ghost small")
def isImage(a: AttachmentDto): Boolean = a.contentType.startsWith("image/")
</script>

<template>
  <section>
    <div class="row att-head">
      <h3 class="grow"><button class="fold" :aria-expanded="s.open.v.toString" @click="toggle(s, props)">{{ if (s.open.v) "▾" else "▸" }} 添付ファイル <span class="muted small">（{{ props.items.size }}）</span></button></h3>
      <template v-if="s.open">
        <button :class='viewClass(s, "tile")' title="タイルで表示" @click='setView(s, props, "tile")'>▦</button>
        <button :class='viewClass(s, "list")' title="リストで表示" @click='setView(s, props, "list")'>☰</button>
      </template>
    </div>
    <template v-if="s.open">
      <div v-if='computed { s.view.v == "list" }' class="att-list">
        <div v-for="a in props.items" :key="a.id" class="att-row">
          <a :href="a.url" target="_blank" rel="noopener" class="thumb" :title="a.fileName">
            <img v-if="isImage(a)" :src="a.url" alt="" loading="lazy">
            <span v-else>📄</span>
          </a>
          <a :href="a.url" target="_blank" rel="noopener" class="grow ell small">{{ a.fileName }}</a>
          <span v-if="a.internal" class="small" title="内部の添付（問い合わせした&quot;ユーザ&quot;には見えません）">🔒</span>
          <span class="muted small">{{ Formats.bytes(a.size) }}</span>
          <button v-if="props.canEdit && props.canPublish" class="ghost small" @click="props.onToggle(a)">{{ if (a.internal) "公開にする" else "内部にする" }}</button>
          <button v-if="props.canEdit" class="ghost small" @click="props.onRemove(a)">削除</button>
        </div>
      </div>
      <div v-else class="atts">
        <div v-for="a in props.items" :key="a.id" class="att">
          <a :href="a.url" target="_blank" rel="noopener" :title="a.fileName">
            <img v-if="isImage(a)" :src="a.url" alt="" loading="lazy">
            <span v-else class="file-icon">📄</span>
          </a>
          <div class="small att-name"><span v-if="a.internal" title="内部の添付（問い合わせした&quot;ユーザ&quot;には見えません）">🔒 </span><a :href="a.url" target="_blank" rel="noopener">{{ a.fileName }}</a></div>
          <div class="muted small">{{ Formats.bytes(a.size) }} <button v-if="props.canEdit && props.canPublish" class="ghost small" @click="props.onToggle(a)">{{ if (a.internal) "公開にする" else "内部にする" }}</button>
          <button v-if="props.canEdit" class="ghost small" @click="props.onRemove(a)">削除</button></div>
        </div>
      </div>
    </template>
  </section>
</template>

<style scoped>
section { margin-bottom: 1.2rem; }
.atts { display: grid; grid-template-columns: repeat(auto-fill, minmax(140px, 1fr)); gap: .6rem; }
.att { border: 1px solid var(--line); border-radius: 8px; padding: .4rem; }
.att img { width: 100%; height: 90px; object-fit: cover; border-radius: 5px; display: block; }
.file-icon { display: flex; height: 90px; align-items: center; justify-content: center; font-size: 2rem; }
.att-name { word-break: break-all; margin-top: .2rem; }
.att-head { align-items: center; gap: .3rem; margin-bottom: .4rem; }
.att-head h3 { margin: 0; }
.fold { all: unset; cursor: pointer; font: inherit; }
.fold:focus-visible { outline: 2px solid var(--accent); border-radius: 4px; }
.att-head .active { background: var(--line); }
.ell { overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.att-list { border-top: 1px solid var(--line); }
.att-row { display: flex; gap: .6rem; align-items: center; padding: .25rem 0; border-bottom: 1px solid var(--line); }
.att-row .thumb { flex: none; width: 32px; height: 32px; display: flex; align-items: center; justify-content: center; }
.att-row .thumb img { width: 32px; height: 32px; object-fit: cover; border-radius: 4px; display: block; }
</style>
