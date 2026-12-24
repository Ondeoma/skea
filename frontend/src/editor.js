// コメント・説明のリッチテキストエディタ（Tiptap）の、skea だけの部分（タスクへのリンク）。共通の部分は editor-base.js。
// ツールバー・候補の一覧・ファイルの選択などの画面は Scala.js（modules/web の Editor.scala）が作り、
// window.skeaEditor.create(area, opts) で作ったエディタを、戻り値の run・isActive などで操作する。
import { Node } from '@tiptap/core'
import { closeHistory } from '@tiptap/pm/history'
import { createBaseEditor } from './editor-base.js'

/** タスクへのリンク（SKEA-12）。中身はタスクID だけで、タイトル・ステータスは表示のときに引く（opts.taskChip）。 */
function taskMention(opts) {
  return Node.create({
    name: 'taskMention',
    group: 'inline',
    inline: true,
    atom: true,
    // 表示した本文からのコピーを、ふつうのリンクより先に読む
    priority: 1100,
    addAttributes() { return { key: { default: null, rendered: false } } },
    parseHTML() {
      const getAttrs = (el) => { const key = opts.taskOfPath(el.getAttribute('href') || ''); return key ? { key } : false }
      return [{ tag: 'a.task-chip', getAttrs, priority: 1100 }, { tag: 'a.task-ref', getAttrs, priority: 1100 }]
    },
    renderHTML({ node }) { return ['a', { class: 'task-ref', href: `/tasks/${node.attrs.key}` }, node.attrs.key] },
    renderText({ node }) { return node.attrs.key },
    addNodeView() { return ({ node }) => ({ dom: opts.taskChip(node.attrs.key), ignoreMutation: () => true }) },
  })
}

/**
 * 保存する JSON。タスクへのリンク（taskMention）は、ふつうのリンク（文字はタスクID）にして渡す。
 * 知らない部品が 1 つでもあるとエディタは本文全体を空で開くので、前の版の画面を開いたままの人が編集しても本文が消えないようにする。
 * 読み込むと taskLinker がまた taskMention にする。
 */
function savedJSON(node) {
  if (node.type === 'taskMention') {
    const link = { type: 'link', attrs: { href: `/tasks/${node.attrs.key}` } }
    return { type: 'text', text: node.attrs.key, marks: [link, ...(node.marks || [])] }
  }
  return node.content ? { ...node, content: node.content.map(savedJSON) } : node
}

/**
 * 打ち終わったタスクID・タスクの URL と、貼ったタスクの URL を、タスクへのリンク（taskMention）に置き換える。check(tr) を変更のたびに呼ぶ。
 * 見るのは変わった所だけ（元に戻す（⌘Z）で文字に戻したものを、また置き換えない）。日本語の変換中は書き換えず、確定してから見る。
 */
function taskLinker(editor, opts) {
  let seen = editor.state.doc

  /** from〜to に触れるタスク（all は本文を読み込んだとき。全部を見る）。 */
  const find = (from, to, all) => {
    const { doc, schema, selection } = editor.state
    const { code, link } = schema.marks
    const found = []
    doc.descendants((block, pos) => {
      if (!block.isTextblock) return true
      const base = pos + 1
      if (block.type.spec.code || (!all && (base + block.content.size + 1 < from || base > to))) return false
      // 文字でないもの（改行・メンションなど）は長さ 1 の区切りとして数え、文字の位置と本文の位置をそろえる
      opts.taskKeys(block.textBetween(0, block.content.size, '', '\ufffc')).forEach(({ at, length, key }) => {
        const [s, e] = [base + at, base + at + length]
        // すぐ後ろの区切り（行の終わりなら、改行で分けた所）が今回打たれたものだけ。カーソルがまだ付いているものは、打っている途中
        const next = e === base + block.content.size ? e + 2 : e + 1
        if (!all && (s > to || next <= from || (selection.empty && selection.from >= s && selection.from <= e))) return
        if (doc.rangeHasMark(s, e, code) || doc.rangeHasMark(s, e, link)) return
        found.push({ s, e, key })
      })
      block.forEach((n, off) => {
        const l = n.isText && link.isInSet(n.marks)
        const [s, e] = [base + off, base + off + n.nodeSize]
        if (!l || (!all && (s > to || e <= from))) return
        const key = opts.taskOfLink(l.attrs.href || '', n.text)
        if (key) found.push({ s, e, key })
      })
      return false
    })
    return found.map((c) => ({ ...c, text: doc.textBetween(c.s, c.e) }))
  }

  const replace = async (found, silent) => {
    if (found.length === 0) return
    // 問い合わせている間に打たれた文字に合わせて、位置をずらす
    const track = ({ transaction, appendedTransactions = [] }) => [transaction, ...appendedTransactions].forEach((tr) => found.forEach((c) => {
      c.s = tr.mapping.map(c.s, 1)
      c.e = tr.mapping.map(c.e, -1)
    }))
    editor.on('transaction', track)
    try {
      const ok = await opts.existingTasks([...new Set(found.map((c) => c.key))])
      if (ok.length === 0) return
      while (!editor.isDestroyed && editor.view.composing) await new Promise((r) => setTimeout(r, 50))
      if (editor.isDestroyed) return
      const { tr, doc, schema } = editor.state
      found.filter((c) => ok.includes(c.key) && c.e > c.s && doc.textBetween(c.s, c.e) === c.text)
        .sort((a, b) => b.s - a.s)
        .forEach((c) => {
          const marks = doc.nodeAt(c.s).marks.filter((m) => m.type !== schema.marks.link)
          tr.replaceWith(c.s, c.e, schema.nodes.taskMention.create({ key: c.key }, null, marks))
        })
      if (!tr.docChanged) return
      tr.setMeta('skTask', true)
      // 読み込んだ本文の置き換えは、編集として数えない。打ったものは、⌘Z で 1 回だけ戻すと文字に戻る
      editor.view.dispatch(silent ? tr.setMeta('addToHistory', false).setMeta('skSilent', true) : closeHistory(tr))
    } finally {
      editor.off('transaction', track)
    }
  }

  const check = (tr) => {
    if (editor.isDestroyed) return
    const doc = editor.state.doc
    if (tr && (tr.getMeta('skTask') || tr.getMeta('history$'))) { seen = doc; return }
    if (tr && tr.getMeta('preventUpdate')) { seen = doc; replace(find(0, 0, true), true); return }
    if (editor.view.composing) return
    const from = seen.content.findDiffStart(doc.content)
    if (from === null) return
    const to = Math.max(from, seen.content.findDiffEnd(doc.content).b)
    seen = doc
    replace(find(from, to, false), false)
  }
  replace(find(0, 0, true), true)
  return check
}

/**
 * エディタを作る。opts は createBaseEditor のものに加えて:
 * { taskKeys(行の文字) => [{at, length, key}], taskOfLink(href, 文字) => タスクID|null, taskOfPath(href) => タスクID|null,
 *   existingTasks([タスクID]) => Promise<[見られるタスクID]>, taskChip(タスクID) => 要素 }
 */
export function createEditor(area, opts) {
  let checkTasks = () => {}
  return createBaseEditor(area, opts, {
    extensions: [taskMention(opts)],
    savedJSON,
    handleDOMEvents: { compositionend: () => { setTimeout(() => checkTasks(), 0); return false } },
    onCreate: (editor) => {
      checkTasks = taskLinker(editor, opts)
      editor.on('transaction', ({ transaction }) => checkTasks(transaction))
    },
  })
}
