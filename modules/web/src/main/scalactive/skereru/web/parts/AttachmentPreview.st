<script lang="scala">
import skereru.web.*
import org.scalajs.dom

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js

// 添付ファイルのプレビュー（画像・PDF・テキスト・音声・動画）. 中身はこの画面で読み込み、blob: の URL で表示する
// （サーバーは添付をダウンロードとして返すまま. 添付の中のスクリプトがこのサイトとして動かないように）.
// ← → で前後の添付、Esc で閉じる. ダウンロードもできる.
//   items: (中身の URL・ファイル名・種類・ダウンロードの URL)
case class Props(items: List[(String, String, String, String)], start: Int, onClose: Unit => Unit)

case class State(index: RV[Int], url: RV[Option[String]] = RV(None), text: RV[Option[String]] = RV(None),
                 error: RV[String] = RV(""), loading: RV[Boolean] = RV(false))

def initState(props: Props) = State(index = RV(props.start))

def mounted(s: State, props: Props): Unit = {
  show(s, props)
  useEventListener[dom.KeyboardEvent](dom.window, "keydown") { e =>
    if (e.key == "ArrowRight") go(s, props, 1) else if (e.key == "ArrowLeft") go(s, props, -1)
  }
  ()
}

def unmounted(s: State): Unit = release(s)

private def release(s: State): Unit = { s.url.v.foreach(dom.URL.revokeObjectURL); s.url := None; s.text := None }

def cur(s: State, props: Props) = s.index.mapC(i => props.items.lift(i))

/** 今の添付を読み込む. */
def show(s: State, props: Props): Unit = props.items.lift(s.index.v).foreach { (src, name, ct, _) =>
  release(s); s.error := ""; s.loading := true
  val i = s.index.v
  val init = new dom.RequestInit { credentials = dom.RequestCredentials.`same-origin` }
  dom.fetch(src, init).toFuture.flatMap { r =>
    if (!r.ok) throw new RuntimeException(s"読み込めませんでした（${r.status}）")
    r.arrayBuffer().toFuture
  }.onComplete { res =>
    if (s.index.v == i) {
      s.loading := false
      res match {
        case scala.util.Success(buf) =>
          Preview.kind(ct, name) match {
            case Some(Preview.Kind.Text) => s.text := Some(js.Dynamic.newInstance(js.Dynamic.global.TextDecoder)("utf-8").decode(new js.typedarray.Uint8Array(buf)).asInstanceOf[String])
            case _ =>
              val blob = new dom.Blob(js.Array(buf), new dom.BlobPropertyBag { `type` = Preview.contentType(ct, name) })
              s.url := Some(dom.URL.createObjectURL(blob))
          }
        case scala.util.Failure(e) => s.error := Option(e.getMessage).getOrElse("読み込めませんでした")
      }
    }
  }
}

def go(s: State, props: Props, d: Int): Unit = {
  val n = s.index.v + d
  if (n >= 0 && n < props.items.size) { s.index := n; show(s, props) }
}

def kindOf(s: State, props: Props, k: Preview.Kind) = s.index.mapC(i => props.items.lift(i).flatMap((_, n, ct, _) => Preview.kind(ct, n)).contains(k))
def name(s: State, props: Props) = s.index.mapC(i => props.items.lift(i).map(_._2).getOrElse(""))
def download(s: State, props: Props) = s.index.mapC(i => props.items.lift(i).map(_._4).getOrElse("#"))
def position(s: State, props: Props) = s.index.mapC(i => if (props.items.size > 1) s"${i + 1} / ${props.items.size}" else "")
def hasPrev(s: State) = s.index.mapC(_ > 0)
def hasNext(s: State, props: Props) = s.index.mapC(_ < props.items.size - 1)
def src(s: State) = s.url.mapC(_.getOrElse(""))
def ready(s: State) = s.url.mapC(_.isDefined)
def textBody(s: State) = s.text.mapC(_.getOrElse(""))
def hasText(s: State) = s.text.mapC(_.isDefined)
</script>

<template>
  <Modal :onClose="props.onClose" :xwide="true">
    <div class="pv-head">
      <b class="grow pv-name" :title="name(s, props)">{{ name(s, props) }}</b>
      <span class="muted small">{{ position(s, props) }}</span>
      <button class="ghost" title="前の添付（←）" :disabled="hasPrev(s).mapC(!_)" @click="go(s, props, -1)">‹</button>
      <button class="ghost" title="次の添付（→）" :disabled="hasNext(s, props).mapC(!_)" @click="go(s, props, 1)">›</button>
      <a class="btn small" :href="download(s, props)" title="ダウンロード">⬇ ダウンロード</a>
      <button class="ghost" title="閉じる（Esc）" @click="props.onClose(())">✕</button>
    </div>
    <div class="pv-body">
      <p v-if="s.loading" class="muted">読み込み中…</p>
      <p v-if="s.error.mapC(_.nonEmpty)" class="err">{{ s.error }}</p>
      <template v-if="ready(s)">
        <img v-if="kindOf(s, props, Preview.Kind.Image)" class="pv-img" :src="src(s)" :alt="name(s, props)">
        <iframe v-if="kindOf(s, props, Preview.Kind.Pdf)" class="pv-pdf" :src="src(s)" :title="name(s, props)"></iframe>
        <audio v-if="kindOf(s, props, Preview.Kind.Audio)" :src="src(s)" controls></audio>
        <video v-if="kindOf(s, props, Preview.Kind.Video)" class="pv-img" :src="src(s)" controls></video>
      </template>
      <pre v-if="hasText(s)" class="pv-text">{{ textBody(s) }}</pre>
    </div>
  </Modal>
</template>

<style scoped>
.pv-head { display: flex; align-items: center; gap: .4rem; margin-bottom: .6rem; }
.pv-name { overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.pv-body { display: flex; justify-content: center; align-items: center; min-height: 50vh; }
.pv-img { max-width: 100%; max-height: 75vh; object-fit: contain; }
.pv-pdf { width: 100%; height: 75vh; border: none; background: #fff; }
.pv-text { width: 100%; max-height: 75vh; overflow: auto; white-space: pre-wrap; word-break: break-word; font-size: .85rem; margin: 0;
  background: var(--side); padding: .8rem; border-radius: 6px; }
</style>
