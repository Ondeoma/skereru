// メール作成のリッチテキストエディタ（Tiptap）。ライブラリを呼ぶ所だけをここに置く。
// ツールバー・ファイルのドロップ・リンクの入力などの画面の処理は Scala.js（modules/web の Editor）。
// 出力は HTML（送信時にサーバーで無害化する）とテキスト（text/plain の本文）。
import { Editor } from '@tiptap/core'
import StarterKit from '@tiptap/starter-kit'
import { Placeholder } from '@tiptap/extensions'
import Image from '@tiptap/extension-image'

// ツールバーの操作（名前 → Tiptap のコマンド）
const COMMANDS = {
  bold: (c) => c.toggleBold(),
  italic: (c) => c.toggleItalic(),
  underline: (c) => c.toggleUnderline(),
  strike: (c) => c.toggleStrike(),
  bulletList: (c) => c.toggleBulletList(),
  orderedList: (c) => c.toggleOrderedList(),
  blockquote: (c) => c.toggleBlockquote(),
  setLink: (c, href) => c.extendMarkRange('link').setLink({ href }),
  unsetLink: (c) => c.extendMarkRange('link').unsetLink(),
  clearFormat: (c) => c.unsetAllMarks().clearNodes(),
  // リンクを入れる（arg は {"href", "text"} の JSON）。後ろに空白を足して、続けて打つ文字がリンクにならないようにする
  insertLink: (c, arg) => {
    const { href, text } = JSON.parse(arg)
    return c.insertContent([{ type: 'text', text, marks: [{ type: 'link', attrs: { href } }] }, { type: 'text', text: ' ' }])
  },
  // 画像を本文のカーソルの位置に入れる（arg は {"src", "alt"} の JSON）
  insertImage: (c, arg) => {
    const { src, alt } = JSON.parse(arg)
    return c.setImage({ src, alt })
  },
}

// 自分が書く部分（署名・引用・転送の見出しより前）の範囲。返信の引用は「見出しの段落 + blockquote」、署名は「-- 」で始まる段落
function ownRange(doc) {
  let to = 0
  let stop = false
  doc.forEach((node, offset, index) => {
    if (stop) return
    const next = index + 1 < doc.childCount ? doc.child(index + 1) : null
    const t = node.textContent
    if (node.type.name === 'blockquote' || t.startsWith('--') || (next && next.type.name === 'blockquote')) {
      stop = true
      return
    }
    to = offset + node.nodeSize
  })
  return { from: 0, to }
}

// 文字列を段落の並びにする（空の行は空の段落）
const paragraphs = (text) =>
  text.split('\n').map((l) => ({ type: 'paragraph', content: l ? [{ type: 'text', text: l }] : [] }))

// 本文に入れられる画像の種類（サーバーが本文の途中に表示するものと同じ）
const IMAGE_TYPES = ['image/png', 'image/jpeg', 'image/gif', 'image/webp']
export const isInlineImage = (f) => IMAGE_TYPES.includes(f.type)

/** el に Tiptap のエディタを作る。opts: html・placeholder・onUpdate・onSelectionUpdate・onPasteImages（貼り付けた画像のファイル）。 */
export function createEditor(el, opts) {
  const editor = new Editor({
    element: el,
    extensions: [
      StarterKit.configure({
        heading: false, codeBlock: false, horizontalRule: false,
        link: { openOnClick: false, autolink: true, protocols: ['http', 'https', 'mailto'], HTMLAttributes: { rel: 'noopener noreferrer', target: '_blank' } },
      }),
      Placeholder.configure({ placeholder: opts.placeholder || '' }),
      // 文字と同じ行に置ける画像. 受け取った人の画面からはみ出さないよう、幅を本文に合わせる
      Image.configure({ inline: true, allowBase64: false, HTMLAttributes: { style: 'max-width:100%;height:auto' } }),
    ],
    editorProps: {
      // 画像の貼り付けは、アップロードしてから本文に入れる（data: の URL のまま入れない）
      handlePaste: (_view, event) => {
        const files = Array.from((event.clipboardData && event.clipboardData.files) || []).filter(isInlineImage)
        if (files.length === 0 || !opts.onPasteImages) return false
        opts.onPasteImages(files)
        return true
      },
    },
    content: opts.html || '',
    onUpdate: () => opts.onUpdate && opts.onUpdate(),
    onSelectionUpdate: () => opts.onSelectionUpdate && opts.onSelectionUpdate(),
  })
  return {
    run: (name, arg) => { COMMANDS[name](editor.chain().focus(), arg).run() },
    isActive: (name) => editor.isActive(name),
    linkHref: () => editor.getAttributes('link').href || '',
    getHTML: () => editor.getHTML(),
    // テキストの本文（段落・改行・引用・箇条書きを保つ）
    getText: () => editor.getText({ blockSeparator: '\n' }),
    isEmpty: () => editor.isEmpty,
    // 自分が書く部分（署名・引用より前）の文字列
    ownText: () => {
      const r = ownRange(editor.state.doc)
      return editor.state.doc.textBetween(r.from, r.to, '\n').trim()
    },
    // 自分が書く部分を text に置き換える（署名・引用との間に空の段落を1つ置く）
    replaceOwn: (text) => {
      const doc = editor.state.doc
      const r = ownRange(doc)
      const rest = r.to < doc.content.size
      editor.chain().focus().insertContentAt(r, paragraphs(text).concat(rest ? [{ type: 'paragraph' }] : [])).run()
    },
    focus: () => { editor.commands.focus('start') },
    destroy: () => { editor.destroy() },
  }
}
