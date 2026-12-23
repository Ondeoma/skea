// コメント・説明のリッチテキストエディタ（Tiptap）の、ライブラリを呼ぶ所だけ。skiwi のエディタを簡略化したもの（同時編集・目次はなし）。
// ツールバー・候補の一覧・ファイルの選択などの画面は Scala.js（modules/web の Editor.scala）が作り、
// window.skeaEditor.create(area, opts) で作ったエディタを、戻り値の run・isActive などで操作する。
import { Editor, Extension, Node } from '@tiptap/core'
import StarterKit from '@tiptap/starter-kit'
import Mention from '@tiptap/extension-mention'
import Image from '@tiptap/extension-image'
import CodeBlockLowlight from '@tiptap/extension-code-block-lowlight'
import { TableKit, TableCell, TableHeader } from '@tiptap/extension-table'
import { TaskList, TaskItem } from '@tiptap/extension-list'
import { Placeholder } from '@tiptap/extensions'
import Suggestion from '@tiptap/suggestion'
import { PluginKey } from '@tiptap/pm/state'
import { closeHistory } from '@tiptap/pm/history'
import { lowlight, loadLanguages, onLanguages } from './lowlight.js'

/** セルの背景色（色名を data-bg に保存し、実際の色は CSS で決める。ダークモード対応）。colors は色名の一覧。 */
function coloredCells(colors) {
  const cellColorAttr = {
    backgroundColor: {
      default: null,
      parseHTML: (el) => { const v = el.getAttribute('data-bg'); return colors.includes(v) ? v : null },
      renderHTML: (a) => (a.backgroundColor ? { 'data-bg': a.backgroundColor } : {}),
    },
  }
  return [
    TableCell.extend({ addAttributes() { return { ...this.parent?.(), ...cellColorAttr } } }),
    TableHeader.extend({ addAttributes() { return { ...this.parent?.(), ...cellColorAttr } } }),
  ]
}

/** 画像: 角・左右のハンドルで大きさを変えられ、寄せ方向（左・中央・右）を持つ。 */
const AlignedImage = Image.extend({
  addAttributes() {
    return {
      ...this.parent?.(),
      align: {
        default: null,
        parseHTML: (el) => { const v = el.getAttribute('data-align'); return v === 'center' || v === 'right' || v === 'left' ? v : null },
        renderHTML: (a) => (a.align ? { 'data-align': a.align } : {}),
      },
    }
  },
  addNodeView() {
    const parent = this.parent?.()
    if (!parent) return null
    return (props) => {
      const nv = parent(props)
      // 寄せ方向と、ボタンで変えた幅（リサイズの表示は width・height の変更を自分では反映しないため）
      const sync = (n) => {
        nv.dom.dataset.align = n.attrs.align || ''
        const img = nv.dom.querySelector('img')
        if (!img) return
        img.style.width = n.attrs.width ? `${n.attrs.width}px` : ''
        img.style.height = n.attrs.width && n.attrs.height ? `${n.attrs.height}px` : (n.attrs.width ? 'auto' : '')
      }
      sync(props.node)
      const update = nv.update
      nv.update = (n, ...rest) => { const ok = update ? update.call(nv, n, ...rest) : true; if (ok) sync(n); return ok }
      return nv
    }
  },
}).configure({
  inline: false,
  allowBase64: false,
  resize: { enabled: true, directions: ['left', 'right', 'bottom-left', 'bottom-right'], minWidth: 48, minHeight: 32, alwaysPreserveAspectRatio: true },
})

/** 言語を選べるコードブロック（未指定なら自動判定でハイライト）。languages は [{id, label}]（表示の順）。 */
function codeBlock(languages) {
  return CodeBlockLowlight.extend({
    addNodeView() {
      return ({ node, editor, getPos }) => {
        let current = node
        const dom = document.createElement('div')
        dom.className = 'sk-code'
        const sel = document.createElement('select')
        sel.className = 'sk-code-lang'
        sel.contentEditable = 'false'
        sel.title = 'コードの言語'
        sel.append(new Option('自動判定', ''))
        languages.forEach(({ id, label }) => sel.append(new Option(label, id)))
        sel.value = node.attrs.language || ''
        sel.disabled = !editor.isEditable
        sel.addEventListener('change', () => {
          const pos = getPos()
          if (typeof pos !== 'number') return
          editor.view.dispatch(editor.state.tr.setNodeAttribute(pos, 'language', sel.value || null))
        })
        const pre = document.createElement('pre')
        const code = document.createElement('code')
        pre.appendChild(code)
        dom.append(sel, pre)
        return {
          dom,
          contentDOM: code,
          update: (n) => {
            if (n.type !== current.type) return false
            current = n
            if (sel.value !== (n.attrs.language || '')) sel.value = n.attrs.language || ''
            return true
          },
          stopEvent: (e) => sel.contains(e.target),
          ignoreMutation: (m) => sel.contains(m.target),
        }
      }
    },
  }).configure({ lowlight, defaultLanguage: null })
}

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

/** 添付したファイルを本文に入れるときの形（画像はそのまま、ほかはファイル名のリンク）。 */
const fileNode = (r) => (r.image
  ? { type: 'image', attrs: { src: r.url, alt: r.name } }
  : [{ type: 'text', text: r.name, marks: [{ type: 'link', attrs: { href: r.url } }] }, { type: 'text', text: ' ' }])

/** steps（[[コマンド名, ...引数], ...]）を1つの変更として続けて行う。 */
const chainOf = (c, steps) => steps.reduce((acc, [name, ...args]) => acc[name](...args), c)

/**
 * エディタを作る。area に Tiptap の編集欄を作る。
 * opts: { content(JSON|null), placeholder, languages([{id,label}]), cellColors([色名]), onChange(json), onSubmit(), autofocus(bool),
 *         mentions(query) => Promise<[項目]>, slashItems(query) => [項目（run(range) を持つ）], popup(空のときの文言) => Suggestion の render,
 *         taskKeys(行の文字) => [{at, length, key}], taskOfLink(href, 文字) => タスクID|null, taskOfPath(href) => タスクID|null,
 *         existingTasks([タスクID]) => Promise<[見られるタスクID]>, taskChip(タスクID) => 要素,
 *         upload(file) => Promise<{url, name, image}> | null, prompt(message, default) => Promise<string|null>, alert(message) }
 */
export function createEditor(area, opts) {
  // 中身が変わったことを知らせるのは、エディタを作り終えてから（初期化中の変更は知らせない）
  let ready = false

  /** アップロードした画像・リンクを、アップロードを始めたときの位置に入れる（その間に打った文字は消さない）。上げられた数を返す。 */
  const uploadFiles = async (files, pos) => {
    let done = 0
    if (!opts.upload) return done
    for (const f of files) {
      // 入れる位置は、アップロードを始めた時点で決め、その後の入力に合わせてずらす
      let at = pos != null ? pos : editor.state.selection.to
      const tracker = ({ transaction }) => { at = transaction.mapping.map(at) }
      editor.on('transaction', tracker)
      try {
        const r = await opts.upload(f)
        if (r) done += 1
        if (!r || editor.isDestroyed) continue
        editor.chain().insertContentAt(Math.min(at, editor.state.doc.content.size), fileNode(r)).run()
      } catch (e) {
        opts.alert(`アップロードできませんでした: ${e && e.message ? e.message : e}`)
      } finally {
        editor.off('transaction', tracker)
      }
    }
    return done
  }

  const submitKey = Extension.create({
    name: 'skSubmit',
    addKeyboardShortcuts() {
      return { 'Mod-Enter': () => { opts.onSubmit && opts.onSubmit(); return true } }
    },
  })

  // 「/」で開くブロックの挿入メニュー（項目と選んだときの処理は Scala.js から）
  const slashCommand = Extension.create({
    name: 'skSlash',
    addProseMirrorPlugins() {
      return [Suggestion({
        editor: this.editor,
        pluginKey: new PluginKey('skSlash'),
        char: '/',
        startOfLine: false,
        allowSpaces: false,
        // コードブロックの中では出さない
        allow: ({ state, range }) => !state.doc.resolve(range.from).parent.type.spec.code,
        items: ({ query }) => opts.slashItems(query),
        command: ({ range, props }) => props.run(range),
        render: opts.popup('該当する項目がありません'),
      })]
    },
  })

  const editor = new Editor({
    element: area,
    content: opts.content || '',
    autofocus: opts.autofocus ? 'end' : false,
    extensions: [
      StarterKit.configure({ codeBlock: false, link: { openOnClick: false, autolink: true, HTMLAttributes: { rel: 'noopener noreferrer nofollow', target: '_blank' } } }),
      AlignedImage,
      codeBlock(opts.languages),
      TableKit.configure({ table: { resizable: false }, tableCell: false, tableHeader: false }),
      ...coloredCells(opts.cellColors),
      TaskList,
      TaskItem.configure({ nested: true }),
      Placeholder.configure({ placeholder: opts.placeholder || '' }),
      Mention.configure({
        HTMLAttributes: { class: 'mention' },
        renderText: ({ node }) => `@${node.attrs.label}`,
        renderHTML: ({ node }) => (/^(g|r):/.test(node.attrs.id || '')
          ? ['span', { class: 'mention group', 'data-group': node.attrs.id }, `@${node.attrs.label}`]
          : ['span', { class: 'mention', 'data-user-id': node.attrs.id }, `@${node.attrs.label}`]),
        suggestion: {
          char: '@',
          items: ({ query }) => opts.mentions(query),
          render: opts.popup('該当するユーザーがいません'),
        },
      }),
      taskMention(opts),
      slashCommand,
      submitKey,
    ],
    editorProps: {
      handleDOMEvents: { compositionend: () => { setTimeout(() => checkTasks(), 0); return false } },
      handlePaste: (view, event) => {
        const files = Array.from(event.clipboardData?.files || [])
        if (files.length === 0 || !opts.upload) return false
        event.preventDefault()
        uploadFiles(files, null)
        return true
      },
      handleDrop: (view, event) => {
        const files = Array.from(event.dataTransfer?.files || [])
        if (files.length === 0 || !opts.upload) return false
        event.preventDefault()
        const pos = view.posAtCoords({ left: event.clientX, top: event.clientY })
        uploadFiles(files, pos ? pos.pos : null)
        return true
      },
    },
    onUpdate: ({ editor, transaction }) => { if (ready && opts.onChange && !transaction.getMeta('skSilent')) opts.onChange(savedJSON(editor.getJSON())) },
  })

  const checkTasks = taskLinker(editor, opts)
  editor.on('transaction', ({ transaction }) => checkTasks(transaction))

  // ハイライトの言語定義は後から読み込み、読み込めたらコードブロックを描き直す（履歴・変更の通知には残さない）
  const rehighlight = () => {
    if (editor.isDestroyed) return
    const tr = editor.state.tr
    editor.state.doc.descendants((n, pos) => { if (n.type.name === 'codeBlock') tr.setNodeMarkup(pos, undefined, n.attrs) })
    if (tr.docChanged) editor.view.dispatch(tr.setMeta('addToHistory', false).setMeta('skSilent', true))
  }
  const offLanguages = onLanguages(rehighlight)
  ;(window.requestIdleCallback || ((f) => setTimeout(f, 300)))(() => loadLanguages())

  /** リンクの URL を聞いて付ける・外す。 */
  const editLink = async () => {
    const prev = editor.getAttributes('link').href || ''
    const url = await opts.prompt('リンクの URL（空にするとリンクを外します）', prev)
    if (url === null || url === undefined) return
    if (url.trim() === '') editor.chain().focus().unsetLink().run()
    else editor.chain().focus().extendMarkRange('link').setLink({ href: url.trim() }).run()
  }
  ready = true

  return {
    getJSON: () => savedJSON(editor.getJSON()),
    setJSON: (json) => editor.commands.setContent(json || '', { emitUpdate: false }),
    isEmpty: () => editor.isEmpty,
    clear: () => editor.commands.clearContent(false),
    focus: () => editor.commands.focus('end'),
    /** カーソルの位置に文字を入れる（絵文字・カスタム絵文字の「:名前:」）。 */
    insertText: (t) => editor.chain().focus().insertContent(t).run(),
    destroy: () => { offLanguages(); editor.destroy() },
    /** steps を行う（例: [['toggleBold']]、[['toggleHeading', { level: 2 }]]）。 */
    run: (steps) => chainOf(editor.chain().focus(), steps).run(),
    /** range（入力した「/…」）を消して steps を行う。文字のある行で選んだときは、その行を変えずに次の行に入れる。 */
    block: (range, steps) => {
      editor.chain().focus().deleteRange(range).run()
      const { $from } = editor.state.selection
      const c = editor.chain().focus()
      chainOf($from.parent.textContent.trim().length > 0 ? c.setTextSelection($from.end()).splitBlock() : c, steps).run()
    },
    editLink,
    uploadFiles,
    /** 添付済みのファイル（{url, name, image}）を、カーソルの位置に入れる。 */
    insertFile: (r) => editor.chain().focus().insertContent(fileNode(r)).run(),
    /** カーソルの画面上の位置（{left, top, bottom}）。 */
    caret: () => editor.view.coordsAtPos(editor.state.selection.from),
    isActive: (type, attrs) => editor.isActive(type, attrs || {}),
    attrs: (type) => editor.getAttributes(type),
    isEditable: () => editor.isEditable,
    width: () => editor.view.dom.clientWidth,
    /** 選択・中身が変わったときに f を呼ぶ（ツールバーの表示の更新）。 */
    onUpdate: (f) => { editor.on('selectionUpdate', f); editor.on('transaction', f) },
  }
}
