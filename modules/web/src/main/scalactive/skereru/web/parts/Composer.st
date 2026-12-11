<script lang="scala">
import skereru.web.*
import io.circe.syntax.*
import org.scalajs.dom
import skereru.shared.*

import java.util.UUID
import scala.scalajs.js
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.util.{Failure, Success}

// メールの作成画面（右下に開く。最小化・下書きの保存・添付・宛先の候補）
case class Props(draft: Draft)

case class State(from: RV[String],
                 to: RV[String],
                 cc: RV[String],
                 bcc: RV[String],
                 subject: RV[String],
                 showCc: RV[Boolean],
                 uploads: RV[List[UploadDto]] = RV(Nil),
                 // 本文の途中に入れた画像（添付の一覧には出さない. 送るのは本文に残っているものだけ）
                 images: RV[List[UploadDto]] = RV(Nil),
                 draftId: RV[Option[UUID]],
                 sending: RV[Boolean] = RV(false),
                 uploading: RV[Int] = RV(0),
                 dirty: RV[Boolean] = RV(false),
                 suggest: RV[List[ContactDto]] = RV(Nil),
                 suggestFor: RV[String] = RV(""),
                 el: ElementRef[dom.HTMLElement] = ElementRef(),
                 editor: RV[Option[EditorHandle]] = RV(None),
                 full: RV[Boolean] = RV(false),
                 picker: RV[Boolean] = RV(false),
                 // AI（skakapo）で下書き: 要点の欄を開いているか・要点・作っている途中か
                 assist: RV[Boolean] = RV(false),
                 instruction: RV[String] = RV(""),
                 drafting: RV[Boolean] = RV(false),
                 assistEl: ElementRef[dom.HTMLTextAreaElement] = ElementRef())

def initState(props: Props) = {
  val i = props.draft.init
  // 下書き・予約の取り消しから戻したときは、本文に表示されているものを画像、ほかを添付とする
  val (images, files) = props.draft.uploads.partition(u => i.html.exists(inBody(_, u)))
  State(RV(if (i.from.nonEmpty) i.from else Store.sendable.headOption.getOrElse("")), RV(i.to.mkString(", ")), RV(i.cc.mkString(", ")),
    RV(i.bcc.mkString(", ")), RV(i.subject), RV(i.cc.nonEmpty || i.bcc.nonEmpty), draftId = RV(i.draftId), uploads = RV(files),
    images = RV(images))
}

/** アップロードした画像が、本文（HTML）に入っているか. */
def inBody(html: String, u: UploadDto): Boolean = html.contains("\"" + UploadDto.url(u.id) + "\"")

def textToHtml(t: String): String =
  t.split("\n", -1).map(l => "<p>" + l.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;") + "</p>").mkString

def mounted(s: State, props: Props): Unit = {
  s.el.foreach { el =>
    val i = props.draft.init
    val h = Editor.create(el, i.html.getOrElse(textToHtml(i.text)), "本文", () => s.dirty := true, files => addFiles(s, files),
      images => addImages(s, images))
    s.editor := Some(h)
    if (i.to.nonEmpty) h.focus()
  }
  // 1分ごとに下書きを保存する（片付けると自動で止まる）
  useInterval(60000)(if (s.dirty.v && !s.sending.v && hasContent(s)) saveDraft(s, props, quiet = true))
  ()
}

def unmounted(s: State): Unit = s.editor.v.foreach(_.destroy())

def hasContent(s: State): Boolean =
  s.to.v.trim.nonEmpty || s.subject.v.trim.nonEmpty || s.editor.v.exists(e => !e.isEmpty()) || s.uploads.v.nonEmpty

def req(s: State, props: Props): ComposeReq = {
  val i = props.draft.init
  def list(v: String) = if (v.trim.isEmpty) Nil else List(v.trim)
  val html = s.editor.v.map(_.getHTML())
  // 本文から消した画像は送らない
  val images = s.images.v.filter(u => html.exists(inBody(_, u)))
  ComposeReq(s.from.v, list(s.to.v), list(s.cc.v), list(s.bcc.v), s.subject.v, s.editor.v.map(_.getText()).getOrElse(""),
    html, (s.uploads.v ++ images).map(_.id), i.inReplyTo, i.forwardOf, s.draftId.v)
}

def send(s: State, props: Props, at: Option[Timestamp] = None): Unit =
  if (s.to.v.trim.isEmpty && s.cc.v.trim.isEmpty && s.bcc.v.trim.isEmpty) Dialog.alert("宛先を入力してください")
  else if (s.uploading.v > 0) Dialog.alert("添付ファイルのアップロードが終わるまでお待ちください")
  else if (s.subject.v.trim.isEmpty) Dialog.confirm("件名がありません。このまま送信しますか？", "送信", danger = false)(doSend(s, props, at))
  else doSend(s, props, at)

/** 日時を指定して送る. */
def sendLater(s: State, props: Props): Unit = When.pick("送信する日時")(t => send(s, props, Some(t)))

/** 送る（すぐに送らず、取り消しの猶予の後か、指定した日時にサーバーが送る）. */
def doSend(s: State, props: Props, at: Option[Timestamp]): Unit = {
  s.sending := true
  Api.post[ScheduledDto]("/api/schedule", ScheduleReq(req(s, props), at).asJson).onComplete {
    case Success(d) =>
      Store.closeDraft(props.draft.seq)
      val wait = d.sendAt.toEpochMilli - js.Date.now()
      if (at.isDefined) Toasts.withAction(s"${When.label(d.sendAt.toDate)} に送信します", "取り消す", Some(8000))(Store.unschedule(d.id))
      else if (wait <= 500) Toasts.show("送信しました")
      else Toasts.withAction("送信しています…", "取り消す", Some(wait.toInt))(Store.unschedule(d.id))
      // 送り終わったころに一覧を取り直す
      dom.window.setTimeout(() => Store.changed(), math.max(1000, wait + 3000))
      Store.changed()
    case Failure(e) =>
      s.sending := false
      Toasts.error(e)
  }
}

def saveDraft(s: State, props: Props, quiet: Boolean): Unit =
  Api.post[DraftSavedDto]("/api/drafts", req(s, props).asJson).onComplete {
    case Success(d) =>
      s.draftId := Some(d.draftId); s.dirty := false
      if (!quiet) Toasts.show("下書きを保存しました")
      Store.changed()
    case Failure(e) => if (!quiet) Toasts.error(e)
  }

/** 閉じる（書きかけなら下書きに保存してから）. */
def close(s: State, props: Props): Unit = {
  if (s.dirty.v && hasContent(s)) saveDraft(s, props, quiet = false)
  Store.closeDraft(props.draft.seq)
}

def discard(s: State, props: Props): Unit = {
  s.draftId.v.foreach(id => Api.update(UpdateMessagesReq.of(List(id)).copy(delete = Some(true))).foreach(_ => Store.changed()))
  Store.closeDraft(props.draft.seq)
}

/** 📎 ボタンで選んだファイルを添付する. */
def attach(s: State, e: dom.Event): Unit = addFiles(s, Dom.takeFiles(e))

/** ファイルをアップロードして添付に加える（📎 ボタン・本文へのドロップ）. */
def addFiles(s: State, files: List[dom.File]): Unit =
  files.foreach { f =>
    s.uploading := s.uploading.v + 1
    Api.upload(f).onComplete { r =>
      s.uploading := s.uploading.v - 1
      r match {
        case Success(u) => s.uploads := s.uploads.v :+ u; s.dirty := true
        case Failure(e) => Toasts.error(e)
      }
    }
  }

/** 画像をアップロードして、本文のカーソルの位置に入れる（🖼 ボタン・本文へのドロップ・貼り付け）. */
def addImages(s: State, files: List[dom.File]): Unit =
  files.foreach { f =>
    s.uploading := s.uploading.v + 1
    Api.upload(f).onComplete { r =>
      s.uploading := s.uploading.v - 1
      r match {
        case Success(u) =>
          s.images := s.images.v :+ u
          s.editor.v.foreach(_.insertImage(UploadDto.url(u.id), u.filename))
          s.dirty := true
        case Failure(e) => Toasts.error(e)
      }
    }
  }

/** skawau のファイルを添付にする（サーバーが skawau から取ってきて、ふつうの添付と同じアップロードにする）. */
def skawauAttach(s: State, items: List[SkawauItemDto]): Unit = if (items.nonEmpty) {
  s.uploading := s.uploading.v + 1
  Api.post[List[UploadDto]]("/api/integrations/skawau/attach", SkawauAttachReq(items.map(_.id)).asJson).onComplete { r =>
    s.uploading := s.uploading.v - 1
    r match {
      case Success(us) => s.uploads := s.uploads.v ++ us; s.dirty := true
      case Failure(e) => Toasts.error(e)
    }
  }
}

/** skawau のファイル・フォルダの URL を、本文のカーソルの位置にリンクとして入れる. */
def skawauLink(s: State, items: List[SkawauItemDto]): Unit = if (items.nonEmpty)
  Toasts.report(Api.post[List[SkawauLinkDto]]("/api/integrations/skawau/links", SkawauAttachReq(items.map(_.id)).asJson)) { ls =>
    s.editor.v.foreach(e => ls.foreach(l => e.insertLink((if (l.isDir) "📁 " else "📄 ") + l.name, l.url)))
    s.dirty := true
  }
def pickers(s: State) = s.picker.mapC(o => if (o) List(true) else Nil)

/** AI で下書き: 要点の欄を開く・閉じる. */
def toggleAssist(s: State): Unit = {
  s.assist := !s.assist.v
  if (s.assist.v) dom.window.setTimeout(() => s.assistEl.foreach(_.focus()), 0)
}

/**
 * 要点から本文の下書きを作り、自分が書く部分（署名・引用より前）に入れる. いまの本文があれば、それを生かして書き直させる.
 * 返信なら、サーバーがスレッドを読んで材料にする.
 */
def makeDraft(s: State, props: Props): Unit =
  if (s.instruction.v.trim.isEmpty) Dialog.alert("どんな内容にするか、要点を入力してください")
  else if (!s.drafting.v) s.editor.v.foreach { e =>
    val i = props.draft.init
    def list(v: String) = if (v.trim.isEmpty) Nil else List(v.trim)
    s.drafting := true
    val r = DraftAssistReq(s.instruction.v.trim, i.inReplyTo, s.subject.v, list(s.to.v), s.from.v, e.ownText())
    Api.post[DraftAssistDto]("/api/integrations/skakapo/draft", r.asJson).onComplete { res =>
      s.drafting := false
      res match {
        case Success(d) =>
          e.replaceOwn(d.text)
          s.dirty := true
          s.assist := false
          s.instruction := ""
          Toasts.show("下書きを入れました。読んで直してから送ってください（元に戻すときは Ctrl+Z）")
        case Failure(err) => Toasts.error(err)
      }
    }
  }

/** 要点の欄で Ctrl+Enter（⌘+Enter）なら作る（送信のショートカットにはしない）. Esc で閉じる. */
def assistKey(s: State, props: Props, e: dom.Event): Unit = {
  val k = e.asInstanceOf[dom.KeyboardEvent]
  if ((k.ctrlKey || k.metaKey) && k.key == "Enter") { k.preventDefault(); k.stopPropagation(); makeDraft(s, props) }
  else if (k.key == "Escape") { k.stopPropagation(); s.assist := false }
}

def draftLabel(s: State) = s.drafting.mapC(b => if (b) "作っています…" else "下書きを作る")

def removeUpload(s: State, u: UploadDto): Unit = { s.uploads := s.uploads.v.filterNot(_.id == u.id); s.dirty := true }

/** 宛先の欄の入力（最後の宛先で候補を出す）. */
def typed(s: State, field: String, rv: RV[String], v: String): Unit = {
  rv := v
  s.dirty := true
  val last = v.split("[,;]").lastOption.getOrElse("").trim
  if (last.length >= 1 && !last.contains("<")) {
    s.suggestFor := field
    Api.contacts(last).foreach(cs => if (s.suggestFor.v == field) s.suggest := cs.take(6))
  } else s.suggest := Nil
}

def pick(s: State, rv: RV[String], c: ContactDto): Unit = {
  val parts = rv.v.split("[,;]").toList.dropRight(1).map(_.trim).filter(_.nonEmpty)
  val item = MailText.quoted(c.name, c.address)
  rv := (parts :+ item).mkString(", ") + ", "
  s.suggest := Nil
}

def hideSuggest(s: State): Unit = dom.window.setTimeout(() => s.suggest := Nil, 200)
def suggestOn(s: State, field: String) = computed { s.suggestFor.v == field && s.suggest.v.nonEmpty }

def title(s: State) = s.subject.mapC(t => if (t.trim.isEmpty) "新規メッセージ" else t)
def cls(s: State, props: Props) = s.full.mapC(f => "composer" + (if (props.draft.minimized) " min" else "") + (if (f) " full" else ""))
def fromOptions: List[Opt] = Store.sendable.map(a => Opt(a, a))
def multipleFrom: Boolean = Store.sendable.size > 1
def isForward(props: Props): Boolean = props.draft.init.forwardOf.isDefined
def sendLabel(s: State) = s.sending.mapC(b => if (b) "送信中…" else "送信")
def uploadingNow(s: State) = s.uploading.mapC(_ > 0)

def key(s: State, props: Props, e: dom.Event): Unit = {
  val k = e.asInstanceOf[dom.KeyboardEvent]
  if ((k.ctrlKey || k.metaKey) && k.key == "Enter") { k.preventDefault(); send(s, props) }
}
</script>

<template>
  <div :class="cls(s, props)" @keydown="key(s, props, event)">
    <div class="titlebar" @click="Store.toggleDraft(props.draft.seq)">
      <span class="grow t">{{ title(s) }}</span>
      <button class="ghost" title="小さくする" @click.stop="Store.toggleDraft(props.draft.seq)">▁</button>
      <button class="ghost" title="画面いっぱいに広げる" @click.stop="s.full := !s.full.v">⤢</button>
      <button class="ghost" title="閉じる（下書きを保存）" @click.stop="close(s, props)">✕</button>
    </div>
    <div class="content">
      <div v-if="multipleFrom" class="line"><span class="lbl">差出人</span><Combo :bind="Some(s.from)" :options="fromOptions" :small="true" /></div>
      <div class="line rel">
        <span class="lbl">宛先</span>
        <input type="text" :value="s.to" @input="typed(s, &quot;to&quot;, s.to, Dom.value(event))" @blur="hideSuggest(s)" autocomplete="off">
        <button v-if="s.showCc.mapC(!_)" class="ghost small" @click="s.showCc := true">Cc Bcc</button>
        <div v-if="suggestOn(s, &quot;to&quot;)" class="sugg">
          <div v-for="c in s.suggest" class="opt" @mousedown.prevent="pick(s, s.to, c)"><b>{{ c.name.getOrElse("") }}</b> <span class="muted">{{ c.address }}</span></div>
        </div>
      </div>
      <template v-if="s.showCc">
        <div class="line rel">
          <span class="lbl">Cc</span>
          <input type="text" :value="s.cc" @input="typed(s, &quot;cc&quot;, s.cc, Dom.value(event))" @blur="hideSuggest(s)" autocomplete="off">
          <div v-if="suggestOn(s, &quot;cc&quot;)" class="sugg">
            <div v-for="c in s.suggest" class="opt" @mousedown.prevent="pick(s, s.cc, c)"><b>{{ c.name.getOrElse("") }}</b> <span class="muted">{{ c.address }}</span></div>
          </div>
        </div>
        <div class="line rel">
          <span class="lbl">Bcc</span>
          <input type="text" :value="s.bcc" @input="typed(s, &quot;bcc&quot;, s.bcc, Dom.value(event))" @blur="hideSuggest(s)" autocomplete="off">
          <div v-if="suggestOn(s, &quot;bcc&quot;)" class="sugg">
            <div v-for="c in s.suggest" class="opt" @mousedown.prevent="pick(s, s.bcc, c)"><b>{{ c.name.getOrElse("") }}</b> <span class="muted">{{ c.address }}</span></div>
          </div>
        </div>
      </template>
      <div class="line"><input type="text" v-model="s.subject" placeholder="件名" class="subject" @input="s.dirty := true"></div>
      <div ref="s.el" class="editor"></div>
      <p v-if="isForward(props)" class="muted small note">元のメールの添付ファイルも一緒に送ります。</p>
      <div v-if="s.uploads.mapC(_.nonEmpty)" class="files">
        <span v-for="u in s.uploads" class="file">📎 {{ u.filename }} <span class="muted">{{ Fmt.bytes(u.size) }}</span>
          <button class="ghost small" title="この添付を外す" @click="removeUpload(s, u)">✕</button></span>
      </div>
      <p v-if="uploadingNow(s)" class="muted small note">アップロード中…</p>
    </div>
    <div v-if="s.assist" class="assist">
      <textarea ref="s.assistEl" v-model="s.instruction" rows="3" maxlength="2000" :disabled="s.drafting" @keydown="assistKey(s, props, event)"
        placeholder="どんな内容にするか、要点を書いてください（例: 了解しました。来週火曜の午後で調整します）"></textarea>
      <div class="assist-foot">
        <span class="muted small grow">AI が本文を書きます。いまの本文があれば、それを生かして書き直します。</span>
        <button class="ghost small" :disabled="s.drafting" @click="s.assist := false">閉じる</button>
        <button class="primary small" :disabled="s.drafting" title="下書きを作る（Ctrl+Enter）" @click="makeDraft(s, props)">{{ draftLabel(s) }}</button>
      </div>
    </div>
    <SkawauPicker v-for="_ in pickers(s)" :onClose="_ => s.picker := false" :onAttach="(l: List[SkawauItemDto]) => skawauAttach(s, l)" :onLink="(l: List[SkawauItemDto]) => skawauLink(s, l)" />
    <div class="foot">
      <button class="primary send" :disabled="s.sending" title="送信（送ったあと、少しの間は取り消せます）" @click="send(s, props)">{{ sendLabel(s) }}</button>
      <button class="ghost" :disabled="s.sending" title="日時を指定して送信" @click="sendLater(s, props)">⏰</button>
      <label class="btn ghost" title="ファイルを添付（画像でないファイルは、本文にドロップしても添付できます）">📎<input type="file" multiple class="hidden" @change="attach(s, event)"></label>
      <button v-if="Store.skakapoReady" class="ghost" title="AI で下書き（要点から本文を作る）" @click="toggleAssist(s)">✨</button>
      <button v-if="Store.skawauReady" class="ghost" :title='AppNames.of("skawau").mapC(n => n + " のファイルを添付する・リンクを入れる")' @click="s.picker := true">☁️</button>
      <span class="grow"></span>
      <button class="ghost" title="下書きを保存" @click="saveDraft(s, props, false)">💾</button>
      <button class="ghost" title="破棄（このメールと下書きを削除します）" @click="discard(s, props)">🗑</button>
    </div>
  </div>
</template>

<style scoped>
.composer { pointer-events: auto; width: 560px; max-width: calc(100vw - 1rem); height: 560px; max-height: calc(100vh - var(--header) - 1rem);
  display: flex; flex-direction: column; background: var(--surface); border-radius: 12px 12px 0 0; box-shadow: 0 8px 10px 1px rgba(0,0,0,.14), 0 3px 14px 2px rgba(0,0,0,.12), 0 5px 5px -3px rgba(0,0,0,.2); }
.composer.full { position: fixed; inset: 6vh 8vw; width: auto; height: auto; max-width: none; border-radius: 12px; }
.composer.min { height: auto; width: 300px; }
.composer.min .content, .composer.min .foot { display: none; }
.titlebar { display: flex; align-items: center; gap: .2rem; padding: .35rem .5rem .35rem .9rem; background: var(--side); border-radius: 12px 12px 0 0; cursor: pointer; }
.titlebar button { padding: 0 .35rem; }
.t { font-weight: 600; font-size: .88rem; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.content { flex: 1; overflow-y: auto; display: flex; flex-direction: column; padding: 0 .9rem; }
.line { display: flex; align-items: center; gap: .4rem; border-bottom: 1px solid var(--line); }
.line input { border: none; box-shadow: none !important; flex: 1; padding: .5rem 0; background: transparent; }
.lbl { color: var(--muted); font-size: .85rem; min-width: 3em; }
.rel { position: relative; }
.sugg { position: absolute; top: 100%; left: 3em; right: 0; z-index: 30; background: var(--surface); border: 1px solid var(--line); border-radius: 8px; box-shadow: var(--shadow); padding: 4px; }
.opt { padding: .35rem .55rem; border-radius: 6px; cursor: pointer; font-size: .86rem; }
.opt:hover { background: var(--accent-weak); }
.subject { font-size: .95rem; }
.editor { flex: 1; min-height: 160px; padding: .6rem 0; }
.note { margin: .3rem 0; }
.files { display: flex; flex-wrap: wrap; gap: .4rem; padding: .4rem 0; }
.file { font-size: .82rem; border: 1px solid var(--line); border-radius: 6px; padding: .15rem .3rem .15rem .5rem; display: inline-flex; align-items: center; gap: .3rem; }
.assist { margin: 0 .9rem; padding: .5rem; border: 1px solid var(--line); border-radius: 8px; background: var(--side); display: flex; flex-direction: column; gap: .4rem; }
.assist textarea { width: 100%; resize: vertical; min-height: 3.5em; font: inherit; }
.assist-foot { display: flex; align-items: center; gap: .4rem; }
.foot { display: flex; align-items: center; gap: .3rem; padding: .6rem .9rem; }
.send { border-radius: 18px; padding: .5rem 1.4rem; font-weight: 600; }
@media (max-width: 720px) {
  .composer:not(.min) { position: fixed; inset: var(--header) 0 0 0; width: auto; height: auto; max-height: none; border-radius: 0; }
}
</style>
