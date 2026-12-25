<script lang="scala">
import io.github.ondeoma.scalactive.st.EventValues.*
import skereru.web.*
import io.circe.syntax.*
import org.scalajs.dom
import skereru.shared.*

import java.util.UUID
import scala.scalajs.js
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

// メッセージの一覧（メールボックス・検索の結果）。選んでまとめて整理できる
// ページは URL の ?page= に残す（メールを開いて戻ったとき、同じページに戻るため）.
// 閲覧ペインを使う設定なら、選んだメールを右側に開く（URL の ?open=）
case class State(list: RV[List[MessageSummaryDto]] = RV(Nil),
                 total: RV[Int] = RV(0),
                 offset: RV[Int] = RV(0),
                 selected: RV[List[String]] = RV(Nil),
                 // 最後にチェックを押したメール（Shift を押しながら押すと、ここからの範囲をまとめて選ぶ）
                 anchor: RV[Option[String]] = RV(None),
                 // 選択のメニューで選んだ条件（名前・検索に足す条件）. ほかのページも含めて選ぶ案内に使う
                 picked: RV[Option[(String, String)]] = RV(None),
                 // ほかのページも含めて選んでいるとき（条件の名前・上限で切ったか）
                 wide: RV[Option[(String, Boolean)]] = RV(None),
                 selMenu: RV[Boolean] = RV(false),
                 loading: RV[Boolean] = RV(true),
                 key: RV[String] = RV(""),
                 // 読み込んだ一覧の条件（ペインを開くなど、一覧に関係しない URL の変化では読み直さない）
                 fetched: RV[String] = RV(""),
                 cursor: RV[Int] = RV(-1),
                 unregister: RV[Option[() => Unit]] = RV(None))

def initState() = State()

/** URL から、表示するメールボックス（なければ全体の検索）と検索の条件を読む. */
def route(): (Option[MailboxDto], String, Boolean) = {
  val p = new dom.URL(dom.window.location.href).pathname
  val q = ReadingPane.param("q").getOrElse("")
  if (p.startsWith("/search")) (None, q, true)
  else if (Store.virtualList(p).isDefined) (None, Store.virtualList(p).get.query, true)
  else (Store.boxByKey(if (p.startsWith("/mail/")) p.drop(6) else "inbox"), q, false)
}

/** 表示するページ（URL の ?page=. 1 から）. */
def pageNo(): Int = ReadingPane.param("page").flatMap(_.toIntOption).filter(_ > 0).getOrElse(1)

/** メールの画面に移る前の、一覧のスクロールの位置（URL ごと. 戻ってきたときに戻す）. */
val scrolls = scala.collection.mutable.Map[String, Double]()

/** 一覧を読む. force でなければ、一覧の条件（メールボックス・検索・ページ）が変わったときだけ読む. */
def load(s: State, force: Boolean = true): Unit = {
  val (box, q, isSearch) = route()
  val key = box.map(_.id.toString).getOrElse("") + "|" + q
  if (key != s.key.v) { clearSel(s); s.anchor := None; s.cursor := -1; s.key := key }
  val size = Store.settings.v.pageSize
  val offset = (pageNo() - 1) * size
  val fetchKey = s"$key|$offset|$size"
  if (force || fetchKey != s.fetched.v) {
    s.fetched := fetchKey
    s.offset := offset
    if (box.isEmpty && !isSearch) { s.loading := false; s.list := Nil; s.total := 0 }
    else {
      pageTitle(box.map(Store.boxLabel).getOrElse(listTitle(q)))
      val at = ReadingPane.here()
      Api.messages(box.map(_.id), q, offset, size).onComplete { r =>
        s.loading := false
        r.fold(Toasts.error, l => {
          // 削除などで、表示していたページが無くなったときは最後のページへ
          if (l.items.isEmpty && offset > 0 && l.total > 0) toPage((l.total - 1) / size + 1, replace = true)
          else {
            s.list := l.items; s.total := l.total
            MailNav.listed(box.map(_.id), q, l)
            syncOpen(s)
            // ほかのページも含めて選んでいる間は、表示していないメールの選択も残す
            if (s.wide.v.isEmpty) s.selected := s.selected.v.filter(id => l.items.exists(_.id.toString == id))
            scrolls.remove(at).foreach(y => dom.window.setTimeout(() => dom.window.scrollTo(0, y.toInt), 0))
          }
        })
      }
    }
  }
}

/** ペインに開いているメールの行にカーソルを合わせ、既読の見た目にする（ペインの「次」「前」で変わったときも）. */
def syncOpen(s: State): Unit = if (ReadingPane.enabled) ReadingPane.openId.foreach { id =>
  val i = s.list.v.indexWhere(_.id.toString == id)
  if (i >= 0) {
    if (!s.list.v(i).seen) s.list := s.list.v.updated(i, s.list.v(i).copy(seen = true))
    if (s.cursor.v != i) { s.cursor := i; dom.window.setTimeout(() => showRow(i), 0) }
  }
}

/** i 番目の行が見えるところまでスクロールする. */
def showRow(i: Int): Unit =
  Option(dom.document.querySelectorAll(".list .row").item(i)).foreach(_.asInstanceOf[js.Dynamic].scrollIntoView(js.Dynamic.literal(block = "nearest")))

/** n ページ目へ（URL の ?page= を変える. 1 ページ目は付けない）. */
def toPage(n: Int, replace: Boolean = false): Unit = {
  val url = Router.withQuery(ReadingPane.here(), "page" -> Option.when(n > 1)(n.toString))
  if (replace) Router.replace(url) else Router.go(url)
}

def mounted(s: State): Unit = {
  // キーボードのショートカット（j/k で動かすカーソルの行、なければ選んだもの）
  def cur: Option[MessageSummaryDto] = s.list.v.lift(s.cursor.v)
  def targets: List[UUID] = if (s.selected.v.nonEmpty) ids(s) else cur.map(_.id).toList
  def move(d: Int): Unit = if (s.list.v.nonEmpty) {
    s.cursor := math.max(0, math.min(s.list.v.size - 1, s.cursor.v + d))
    showRow(s.cursor.v)
    // 閲覧ペインでメールを開いているときは、動かした先のメールを開く
    if (ReadingPane.enabled && ReadingPane.openId.isDefined) cur.foreach(open(s, _))
  }
  def onTargets(f: => Unit): Unit = if (targets.nonEmpty) { if (s.selected.v.isEmpty) s.selected := targets.map(_.toString); f }
  s.unregister := Some(Shortcuts.register(
    "j" -> (() => move(1)), "k" -> (() => move(-1)),
    "o" -> (() => cur.foreach(open(s, _))), "Enter" -> (() => cur.foreach(open(s, _))),
    "x" -> (() => cur.foreach(m => toggle(s, m.id.toString, !isSel(s, m.id.toString).v))),
    "s" -> (() => cur.foreach(m => star(s, m))),
    "e" -> (() => onTargets(archive(s))),
    "#" -> (() => onTargets(remove(s))),
    "b" -> (() => onTargets(snooze(s)))
  ))
  load(s)
  watch(Store.tick, false)((_, _) => load(s))
  watch(Router.href, false)((_, _) => { load(s, force = false); syncOpen(s) })
}

def box = computed { Router.href.v; Store.mailboxes.v; route()._1 }
def use(): Option[String] = route()._1.flatMap(_.specialUse)
def isSentLike = computed { Router.href.v; use().exists(u => u == SpecialUse.Sent || u == SpecialUse.Drafts) }
def inTrash = computed { Router.href.v; use().exists(u => u == SpecialUse.Trash || u == SpecialUse.Junk) }
def inJunk = computed { Router.href.v; use().contains(SpecialUse.Junk) }
def title = computed { Router.href.v; Store.mailboxes.v; val (b, q, _) = route(); b.map(Store.boxLabel).getOrElse(listTitle(q)) }

/** 検索の一覧の見出し（スター付きは検索ではなく、ひとつの一覧として見せる）. */
def listTitle(q: String): String = Store.virtualList(new dom.URL(dom.window.location.href).pathname).map(_.title).getOrElse(s"「$q」の検索結果")
def inSnoozed = computed { Router.href.v; new dom.URL(dom.window.location.href).pathname == "/snoozed" }

def ids(s: State): List[UUID] = s.selected.v.map(UUID.fromString)
def anySelected(s: State) = s.selected.mapC(_.nonEmpty)
def allSelected(s: State) = computed { s.list.v.nonEmpty && s.selected.v.size == s.list.v.size }
def toggleAll(s: State): Unit = if (allSelected(s).v || s.wide.v.isDefined) clearSel(s) else pick(s, "すべて", "", _ => true)

/** 選択を解く（ほかのページも含めた選択も）. */
def clearSel(s: State): Unit = { s.selected := Nil; s.picked := None; s.wide := None }

/** 選択のメニュー（Gmail と同じ）: このページで、条件に合うメールを選ぶ. 名前・検索に足す条件・このページでの判定. */
val selOptions: List[(String, String, MessageSummaryDto => Boolean)] = List(
  ("すべて", "", _ => true),
  ("既読", "is:read", _.seen),
  ("未読", "is:unread", !_.seen),
  ("スター付き", "is:starred", _.flagged),
  ("スターなし", "is:unstarred", !_.flagged)
)
def pick(s: State, label: String, cond: String, f: MessageSummaryDto => Boolean): Unit = {
  s.selMenu := false
  s.wide := None
  s.selected := s.list.v.filter(f).map(_.id.toString)
  s.picked := Some((label, cond))
}
def pickOpt(s: State, o: (String, String, MessageSummaryDto => Boolean)): Unit = pick(s, o._1, o._2, o._3)

/** ほかのページも含めて、条件に合うメールをすべて選ぶ（今の一覧の条件に、選んだ条件を足して探す）. */
def selectWide(s: State): Unit = s.picked.v.foreach { (label, cond) =>
  val (b, q, _) = route()
  Toasts.report(Api.messageIds(b.map(_.id), (q + " " + cond).trim)) { r =>
    s.selected := r.ids.map(_.toString)
    s.wide := Some((label, r.capped))
  }
}
/** 「ほかのページも含めて選ぶ」の案内を出すか（このページで選んだ後、ほかのページがあるとき）. */
def offerWide(s: State) = computed { s.picked.v.isDefined && s.wide.v.isEmpty && s.total.v > s.list.v.size && s.selected.v.nonEmpty }
def offerText(s: State) = computed {
  s.picked.v.fold("") { (label, _) =>
    if (label == "すべて") s"このページの ${s.selected.v.size} 件を選択しました。"
    else s"このページで「$label」の ${s.selected.v.size} 件を選択しました。"
  }
}
def offerButton(s: State) = computed {
  s.picked.v.fold("") { (label, _) =>
    if (label == "すべて") s"この一覧の ${s.total.v} 件をすべて選択" else s"「$label」のメールを、ほかのページも含めてすべて選択"
  }
}
def wideText(s: State) = computed {
  s.wide.v.fold("") { (label, capped) =>
    val what = if (label == "すべて") "この一覧の" else s"「$label」の"
    s"${what}メール ${s.selected.v.size} 件を、ほかのページも含めて選択しています。" + (if (capped) "（多すぎるため、新しいものから選べる数までにしています）" else "")
  }
}

def act(s: State, r: UpdateMessagesReq, msg: String, undo: Option[UpdateMessagesReq] = None): Unit =
  Toasts.report(Api.update(r)) { n =>
    // 操作したメールだけ選択から外す（スワイプで 1 通を操作したときに、ほかの選択を残す）
    if (r.ids.map(_.toString).toSet == s.selected.v.toSet) clearSel(s) else s.selected := s.selected.v.filterNot(id => r.ids.exists(_.toString == id))
    Toasts.show(s"${n.count} 件を$msg", action = undo.map(u => "元に戻す" -> (() => Toasts.report(Api.update(u))(_ => Store.changed()))), ms = undo.map(_ => 8000))
    Store.changed()
  }


def markRead(s: State, read: Boolean): Unit = act(s, UpdateMessagesReq.of(ids(s)).copy(seen = Some(read)), if (read) "既読にしました" else "未読にしました")
def snooze(s: State): Unit = Store.snooze(ids(s))(() => clearSel(s))
def unsnooze(s: State): Unit = { Store.unsnooze(ids(s)); clearSel(s) }

/** アーカイブする（t は対象. 省くと選んだメール）. */
def archive(s: State, t: List[UUID] = Nil): Unit = Store.special(SpecialUse.Archive).foreach { a =>
  val x = if (t.isEmpty) ids(s) else t
  val from = box.v.map(_.id)
  act(s, UpdateMessagesReq.of(x).copy(moveTo = Some(a.id)), "アーカイブしました", from.map(f => UpdateMessagesReq.of(x).copy(moveTo = Some(f))))
}
/** 削除のボタンのヒント（ゴミ箱では完全に削除になる）. */
def deleteTip = inTrash.mapC(t => if (t) "完全に削除（元に戻せません）" else "削除（ゴミ箱へ移します）")

/** 削除する（ゴミ箱・迷惑メールでは完全に削除. t は対象. 省くと選んだメール）. */
def remove(s: State, t: List[UUID] = Nil): Unit = {
  val x = if (t.isEmpty) ids(s) else t
  if (inTrash.v) Dialog.confirm(s"${x.size} 件を完全に削除しますか？（元に戻せません）", "完全に削除") { act(s, UpdateMessagesReq.of(x).copy(delete = Some(true)), "完全に削除しました") }
  else {
    val from = box.v.map(_.id)
    act(s, UpdateMessagesReq.of(x).copy(delete = Some(true)), "ゴミ箱へ移動しました", from.map(f => UpdateMessagesReq.of(x).copy(moveTo = Some(f))))
  }
}

// ---------------------------------------------------------------- スワイプ（スマホ）

/** 行を押した: 右へスワイプでアーカイブ（ゴミ箱・迷惑メールではしない）、左へスワイプで削除. */
def swipe(s: State, m: MessageSummaryDto, e: dom.Event): Unit =
  Swipe.start(e, left = Some(() => remove(s, List(m.id))), right = Option.when(!inTrash.v)(() => archive(s, List(m.id))))
def swipeTip = inTrash.mapC(t => if (t) "完全に削除" else "削除")
def spam(s: State, yes: Boolean): Unit = act(s, UpdateMessagesReq.of(ids(s)).copy(spam = Some(yes)), if (yes) "迷惑メールとして報告しました" else "迷惑メールではないと報告しました")
def move(s: State): Unit = {
  val choices = Store.mailboxes.v.filterNot(b => box.v.exists(_.id == b.id)).map(b => b.id.toString -> Store.boxLabel(b))
  Dialog.choose("移動先のメールボックス", choices, "移動") { id => act(s, UpdateMessagesReq.of(ids(s)).copy(moveTo = Some(UUID.fromString(id))), "移動しました") }
}
def empty(s: State): Unit = box.v.foreach { b =>
  Dialog.confirm(s"${Store.boxLabel(b)}のメッセージをすべて完全に削除しますか？（元に戻せません）", "空にする") {
    Toasts.report(Api.post[UpdatedDto](s"/api/mailboxes/${b.id}/empty")) { n => Toasts.show(s"${n.count} 件を削除しました"); Store.changed() }
  }
}
def renameBox(): Unit = box.v.filter(_.specialUse.isEmpty).foreach { b =>
  Dialog.prompt("新しい名前", b.name, "変更") { n =>
    Toasts.report(Api.patchUnit(s"/api/mailboxes/${b.id}", RenameMailboxReq(n.trim).asJson)) { _ => Store.changed() }
  }
}
def deleteBox(): Unit = box.v.filter(_.specialUse.isEmpty).foreach { b =>
  Dialog.confirm(s"メールボックス「${b.name}」と中のメッセージを削除しますか？", "削除") {
    Toasts.report(Api.delete(s"/api/mailboxes/${b.id}")) { _ => Store.changed(); Router.go("/mail/inbox") }
  }
}

def star(s: State, m: MessageSummaryDto): Unit =
  Toasts.report(Api.update(UpdateMessagesReq.of(List(m.id)).copy(flagged = Some(!m.flagged)))) { _ =>
    s.list := s.list.v.map(x => if (x.id == m.id) x.copy(flagged = !m.flagged) else x)
  }

def open(s: State, m: MessageSummaryDto): Unit =
  if (m.draft) Toasts.report(Api.get[ComposeResumeDto](s"/api/drafts/${m.id}"))(r => Store.compose(r.req, r.uploads))
  else if (ReadingPane.enabled) {
    ReadingPane.open(m.id.toString)
    syncOpen(s)
  } else {
    scrolls(ReadingPane.here()) = dom.window.scrollY
    Router.go(s"/m/${m.id}")
  }

// ---------------------------------------------------------------- 検索の条件の札

/** 検索の結果を見ているときの、条件の札（表示・その条件を外した検索）. */
def chips = computed { Router.href.v; Search.current.map(q => Search.chips(SearchQuery.parse(q))).getOrElse(Nil) }
def searching = computed { Router.href.v; Search.current.isDefined }
def currentQuery: String = Search.current.getOrElse("")

// ---------------------------------------------------------------- 閲覧ペイン

def paneMode = computed { Store.settings.v.readingPane && ReadingPane.wide.v }
/** ペインに開くメール（v-for で、メールが変わったら作り直す）. */
def openIds = computed { Router.href.v; if (paneMode.v) ReadingPane.openId.toList else Nil }
def noneOpen = computed { paneMode.v && openIds.v.isEmpty }
def mailClass = paneMode.mapC(p => if (p) "mail paned" else "mail")
def splitClass = paneMode.mapC(p => if (p) "split" else "")
def paneTip = Store.settings.mapC(x => if (x.readingPane) "閲覧ペインをやめる（メールを開くと、画面全体に表示する）" else "閲覧ペイン（一覧でメールを選ぶと、右側に中身を表示する）")
def paneBtnClass = Store.settings.mapC(x => if (x.readingPane) "ghost tool-ic only-pc on" else "ghost tool-ic only-pc")

/** 閲覧ペインを使うかを切り替えて、設定に保存する. */
def togglePane(): Unit = {
  val x = Store.settings.v.copy(readingPane = !Store.settings.v.readingPane)
  if (!x.readingPane) ReadingPane.close()
  Store.saveSettings(x)()
}

def toggle(s: State, id: String, on: Boolean): Unit = s.selected := (if (on) (s.selected.v :+ id).distinct else s.selected.v.filterNot(_ == id))

/** チェックを押した. Shift を押しながらなら、前に押したメールからこのメールまでを、押したチェックと同じ状態にする（Gmail と同じ）. */
def check(s: State, id: String, e: dom.Event): Unit = {
  val on = e.checked
  val shift = e.asInstanceOf[dom.MouseEvent].shiftKey
  val order = s.list.v.map(_.id.toString)
  val range = s.anchor.v.filter(_ => shift).map(order.indexOf).filter(_ >= 0).zip(Some(order.indexOf(id)).filter(_ >= 0)).map {
    (a, b) => order.slice(math.min(a, b), math.max(a, b) + 1)
  }
  range match {
    case Some(ids) => s.selected := (if (on) (s.selected.v ++ ids).distinct else s.selected.v.filterNot(ids.contains))
    case None => toggle(s, id, on)
  }
  s.anchor := Some(id)
}
def isSel(s: State, id: String) = s.selected.mapC(_.contains(id))

def who(m: MessageSummaryDto): String =
  if (isSentLike.v) "To: " + m.to.map(Fmt.addr).mkString(", ") else m.from.map(Fmt.addr).getOrElse("(差出人なし)")
def rowClass(m: MessageSummaryDto): String = "row" + (if (m.seen) "" else " unread")
/** キーボードのカーソルの行・ペインに開いている行も示す. */
def rowClassAt(s: State, m: MessageSummaryDto) = computed {
  val c = s.cursor.v
  rowClass(m) + (if (s.list.v.lift(c).exists(_.id == m.id)) " cursor" else "") + (if (openIds.v.contains(m.id.toString)) " open" else "") +
    (if (s.selected.v.contains(m.id.toString)) " selected" else "")
}

def unmounted(s: State): Unit = s.unregister.v.foreach(f => f())
def range(s: State) = computed {
  val t = s.total.v
  if (t == 0) "" else s"${s.offset.v + 1}–${math.min(t, s.offset.v + s.list.v.size)} / $t"
}
def page(s: State, dir: Int): Unit = {
  val p = pageNo() + dir
  if (p >= 1 && (p - 1) * Store.settings.v.pageSize < s.total.v) toPage(p)
}
def hasPrev(s: State) = s.offset.mapC(_ > 0)
def hasNext(s: State) = computed { s.offset.v + s.list.v.size < s.total.v }
def isEmpty(s: State) = computed { !s.loading.v && s.list.v.isEmpty }
def isFolder = computed { box.v.exists(_.specialUse.isEmpty) }
</script>

<template>
  <div :class="mailClass">
    <div :class='anySelected(s).mapC(x => if (x) "bar picking" else "bar")'>
      <span class="selbox" v-click-outside="if (s.selMenu.v) s.selMenu := false">
        <input type="checkbox" :checked="allSelected(s)" @change="toggleAll(s)" title="このページをすべて選ぶ">
        <button class="ghost caret" title="条件で選ぶ（すべて・既読・未読・スター）" @click="s.selMenu := !s.selMenu.v">▾</button>
        <div v-if="s.selMenu" class="selmenu">
          <button v-for="o in selOptions" class="ghost" @click="pickOpt(s, o)">{{ o._1 }}</button>
          <button class="ghost" @click="s.selMenu := false; clearSel(s)">選択解除</button>
        </div>
      </span>
      <template v-if="anySelected(s)">
        <button v-if="inTrash.mapC(!_)" class="ghost" title="アーカイブ（受信トレイから外して保管します。検索や「アーカイブ」からいつでも見られます）" @click="archive(s)">🗄</button>
        <button v-if="inSnoozed.mapC(!_)" class="ghost" title="スヌーズ（指定した日時まで一覧から隠し、その日時に受信トレイへ戻す）" @click="snooze(s)">⏰</button>
        <button v-if="inSnoozed" class="ghost" title="スヌーズを解除して、元の場所に戻す" @click="unsnooze(s)">⏰ 解除</button>
        <button v-if="inJunk.mapC(!_)" class="ghost" title="迷惑メールとして報告（迷惑メールに移し、今後の判定に学ばせます）" @click="spam(s, true)">🚫</button>
        <button v-if="inJunk" class="ghost" @click="spam(s, false)">迷惑メールではない</button>
        <button class="ghost" :title="deleteTip" @click="remove(s)">🗑</button>
        <span class="sep"></span>
        <button class="ghost" title="選んだメールを既読にする" @click="markRead(s, true)">✉️ 既読</button>
        <button class="ghost" title="選んだメールを未読にする" @click="markRead(s, false)">未読</button>
        <button class="ghost" title="選んだメールをフォルダへ移動" @click="move(s)">📁<span class="hide-sp"> 移動</span></button>
      </template>
      <template v-else>
        <!-- 「⟳」の文字はフォントによって小さく出るので、SVG のアイコンにする -->
        <button class="ghost tool-ic" title="最新の状態に更新" aria-label="更新" @click="Store.changed()"><svg viewBox="0 0 24 24" width="20" height="20" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M20 11a8 8 0 1 0-2.3 5.7"/><path d="M20 4v7h-7"/></svg></button>
        <button v-if="inTrash" class="ghost small" @click="empty(s)">すべて完全に削除</button>
        <button v-if="isFolder" class="ghost small" @click="renameBox()">名前を変える</button>
        <button v-if="isFolder" class="ghost small" @click="deleteBox()">削除</button>
      </template>
      <span class="grow"></span>
      <button :class="paneBtnClass" :title="paneTip" aria-label="閲覧ペイン" @click="togglePane()"><svg viewBox="0 0 24 24" width="20" height="20" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><rect x="3" y="4" width="18" height="16" rx="2"/><path d="M10 4v16"/></svg></button>
      <span class="muted small nowrap">{{ range(s) }}</span>
      <button class="ghost tool-ic" title="前へ" aria-label="前へ" :disabled="hasPrev(s).mapC(!_)" @click="page(s, -1)"><svg viewBox="0 0 24 24" width="20" height="20" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M15 18l-6-6 6-6"/></svg></button>
      <button class="ghost tool-ic" title="次へ" aria-label="次へ" :disabled="hasNext(s).mapC(!_)" @click="page(s, 1)"><svg viewBox="0 0 24 24" width="20" height="20" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M9 18l6-6-6-6"/></svg></button>
    </div>
    <div v-if="offerWide(s)" class="wide">{{ offerText(s) }} <button class="link" @click="selectWide(s)">{{ offerButton(s) }}</button></div>
    <div v-if="s.wide.mapC(_.isDefined)" class="wide">{{ wideText(s) }} <button class="link" @click="clearSel(s)">選択を解除</button></div>
    <div v-if="searching" class="chips">
      <span v-for="c in chips" :key="c._1" class="chip">{{ c._1 }}<button class="ghost x" title="この条件を外して探す" @click="Search.go(c._2.render)">✕</button></span>
      <span class="grow"></span>
      <button class="ghost small" title="詳しい条件の欄で、条件を変える" @click.stop="Search.panel := true">条件を変える</button>
      <button class="ghost small" title="この条件をサイドバーに保存して、いつでも同じ検索ができるようにする" @click="Search.save(currentQuery)">この検索を保存</button>
    </div>
    <h1 class="title only-sp">{{ title }}</h1>
    <div :class="splitClass">
    <div class="list">
      <div v-for="m in s.list" :key="m.id" class="swipe">
      <span class="sw sw-r">🗄 アーカイブ</span><span class="sw sw-l">🗑 {{ swipeTip }}</span>
      <div :class="rowClassAt(s, m)" @pointerdown="swipe(s, m, event)" @click="if (!Swipe.justSwiped()) open(s, m)">
        <span class="cell" @click.stop="()"><input type="checkbox" title="選ぶ（まとめて操作する）" :checked="isSel(s, m.id.toString)" @click="check(s, m.id.toString, event)"></span>
        <button :class='if (m.flagged) "ghost star on" else "ghost star"' :title='if (m.flagged) "スターを外す" else "スターを付ける（あとで見返す印）"' @click.stop="star(s, m)">{{ if (m.flagged) "★" else "☆" }}</button>
        <span class="from">{{ who(m) }}<span v-if="m.threadCount > 1" class="n">{{ m.threadCount }}</span></span>
        <span class="subj">
          <span v-if="m.draft" class="draft">下書き</span>
          <b>{{ if (m.subject.isEmpty) "(件名なし)" else m.subject }}</b><span class="muted"> — {{ m.preview }}</span>
        </span>
        <span class="clip">{{ if (m.hasAttachments) "📎" else "" }}</span>
        <span class="date" :title="Fmt.dateTime(m.date)">{{ Fmt.short(m.date) }}</span>
      </div>
      </div>
      <p v-if="isEmpty(s)" class="empty">メッセージはありません</p>
      <p v-if="s.loading" class="empty">読み込み中…</p>
    </div>
    <div v-if="paneMode" class="pane">
      <ThreadView v-for="id in openIds" :key="id" :messageId="id" :pane="true" />
      <p v-if="noneOpen" class="empty">メールを選ぶと、ここに中身を表示します</p>
    </div>
    </div>
  </div>
</template>

<style scoped>
/* スワイプ: 行の下に、操作の色と名前を敷く（向きは Swipe が data-dir に入れる） */
.swipe { position: relative; }
.swipe[data-dir] { overflow: hidden; }
.swipe .sw { position: absolute; top: 0; bottom: 0; display: none; align-items: center; padding: 0 1.2rem; color: #fff; font-weight: 600; font-size: .9rem; }
.swipe .sw-r { left: 0; right: 0; background: #1e8e3e; }
.swipe .sw-l { left: 0; right: 0; justify-content: flex-end; background: #c5221f; }
.swipe[data-dir="right"] .sw-r, .swipe[data-dir="left"] .sw-l { display: flex; opacity: .6; }
.swipe.armed .sw { opacity: 1; }
.row { position: relative; touch-action: pan-y; }
.chips { display: flex; align-items: center; flex-wrap: wrap; gap: .35rem; padding: .45rem .9rem; border-bottom: 1px solid var(--line); }
.chip { display: inline-flex; align-items: center; gap: .15rem; padding: .15rem .25rem .15rem .7rem; border-radius: 999px; background: var(--accent-weak);
  font-size: .82rem; max-width: 22rem; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.chip .x { padding: 0 .35rem; font-size: .7rem; border-radius: 50%; }
.tool-ic.on { color: var(--accent); background: var(--accent-weak); }
/* 閲覧ペイン: 一覧と中身を左右に並べ、それぞれをスクロールする */
.mail.paned { height: calc(100vh - var(--header)); }
.split { flex: 1; min-height: 0; display: grid; grid-template-columns: minmax(340px, 38%) 1fr; }
.split .list, .pane { overflow-y: auto; min-height: 0; }
.pane { border-left: 1px solid var(--line); }
.mail { display: flex; flex-direction: column; }
.bar { position: sticky; top: var(--header); z-index: 50; display: flex; align-items: center; gap: .2rem; padding: .35rem .8rem; background: var(--bg);
  border-bottom: 1px solid var(--line); min-height: 46px; }
.tool-ic { width: 36px; height: 36px; padding: 0; display: inline-flex; align-items: center; justify-content: center; border-radius: 50%; }
.tool-ic svg { display: block; }
.bar input[type="checkbox"] { margin: 0 0 0 .45rem; }
.selbox { position: relative; display: inline-flex; align-items: center; margin-right: .4rem; }
.caret { padding: 0 .3rem; font-size: .75rem; }
.selmenu { position: absolute; top: 100%; left: 0; z-index: 60; background: var(--surface); border: 1px solid var(--line); border-radius: 8px; box-shadow: var(--shadow);
  padding: 4px; display: flex; flex-direction: column; min-width: 9rem; }
.selmenu button { justify-content: flex-start; text-align: left; padding: .4rem .7rem; }
.wide { text-align: center; padding: .5rem .8rem; background: var(--accent-weak); font-size: .88rem; }
.link { background: none; border: none; color: var(--accent); padding: 0 .2rem; cursor: pointer; font-weight: 600; }
.link:hover { text-decoration: underline; }
.sep { width: 1px; height: 20px; background: var(--line); margin: 0 .3rem; }
.title { font-size: 1.1rem; margin: .6rem .9rem; }
.row { display: grid; grid-template-columns: 34px 30px minmax(120px, 210px) 1fr 24px 76px; align-items: center; gap: .3rem; padding: 0 .9rem 0 .5rem;
  height: 42px; border-bottom: 1px solid var(--line); cursor: pointer; font-size: .9rem; background: var(--row, var(--bg)); }
.row:hover { box-shadow: inset 1px 0 0 var(--line), inset -1px 0 0 var(--line), 0 1px 2px rgba(60,64,67,.25); position: relative; z-index: 1; }
/* 未読は明るい面に太字、既読は沈んだ面に通常の太さ（カーソル・開いている行の色は、この後に当てる） */
.row { --row: var(--read-bg); color: var(--read-fg); }
.row b { font-weight: 400; }
.row.unread { --row: var(--unread-bg); color: var(--unread-fg); font-weight: 700; }
.row.unread b { font-weight: 700; }
.row.cursor { --row: var(--hover); box-shadow: inset 3px 0 0 var(--accent); }
.row.open { --row: var(--open-bg); }
.row.selected { --row: var(--sel-bg); color: var(--unread-fg); }
.row.selected .muted { color: inherit; }
.cell { display: flex; justify-content: center; }
.star { padding: 0 .2rem; font-size: 1.05rem; color: var(--muted); }
.star.on { color: #f4b400; }
.from { overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.n { color: var(--muted); font-weight: 400; font-size: .78rem; margin-left: .3rem; }
.subj { overflow: hidden; text-overflow: ellipsis; white-space: nowrap; font-weight: 400; }
.draft { color: var(--danger); margin-right: .4rem; font-weight: 600; }
.date { text-align: right; font-size: .8rem; white-space: nowrap; }
.clip { text-align: center; }
/* 一覧の幅が狭いとき（閲覧ペイン・スマホ）は、行を 2 段にする */
.split .row { grid-template-columns: 28px 24px 1fr 60px; grid-template-rows: auto auto; height: auto; padding: .45rem .6rem .45rem .2rem; row-gap: .1rem; }
.split .from { grid-column: 3; }
.split .date { grid-column: 4; }
.split .subj { grid-column: 3 / span 2; grid-row: 2; }
.split .clip { display: none; }
.split .cell, .split .star { grid-row: 1 / span 2; }
@media (max-width: 720px) {
  /* 選んでいる間は、操作のボタンを画面の幅に収める（件数・ページの送りは隠し、入らなければ折り返す） */
  .bar { padding: .35rem .5rem; }
  .bar.picking { gap: 0; flex-wrap: wrap; }
  .bar.picking > button { padding: .35rem .45rem; }
  .bar.picking > .grow ~ * { display: none; }
  .row { grid-template-columns: 28px 24px 1fr 60px; grid-template-rows: auto auto; height: auto; padding: .45rem .6rem .45rem .2rem; row-gap: .1rem; }
  .from { grid-column: 3; }
  .date { grid-column: 4; }
  .subj { grid-column: 3 / span 2; grid-row: 2; }
  .clip { display: none; }
  .cell, .star { grid-row: 1 / span 2; }
}
</style>
