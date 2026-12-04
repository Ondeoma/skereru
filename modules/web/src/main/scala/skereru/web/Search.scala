package skereru.web

import io.github.ondeoma.scalactive.components.ComponentManager.*
import io.github.ondeoma.scalactive.routes.Router
import skereru.shared.*

import scala.scalajs.js

/** 検索の画面の部品で共有するもの（検索パネルの開閉・条件の札・保存した検索・振り分けへの変換）. */
object Search {

  /** 検索パネルを開いているか. */
  val panel: RV[Boolean] = RV(false)

  /** ヘッダーの検索欄の文字（検索パネルで欄を変えると、こちらも変わる）. */
  val text: RV[String] = RV("")

  /** この条件で探す（空なら受信トレイ）. */
  def go(q: String): Unit = {
    panel := false
    val t = q.trim
    Router.go(if (t.isEmpty) "/mail/inbox" else "/search?q=" + Api.enc(t))
  }

  /** 今の検索の条件（/search のときだけ）. */
  def current: Option[String] =
    if (new org.scalajs.dom.URL(org.scalajs.dom.window.location.href).pathname.startsWith("/search"))
      ReadingPane.param("q")
    else None

  // ---------------------------------------------------------------- 日付

  private def ymd(d: js.Date): String =
    f"${d.getFullYear().toInt}%04d-${d.getMonth().toInt + 1}%02d-${d.getDate().toInt}%02d"

  /** 今日（ブラウザの日付）. */
  def today(): String = ymd(new js.Date())

  /** 日付を n 日ずらす. */
  def shift(date: String, n: Int): String = {
    val p = date.split("-").map(_.toInt)
    ymd(new js.Date(p(0), p(1) - 1, p(2) + n))
  }

  // ---------------------------------------------------------------- 条件の札

  /** 結果の上に並べる条件の札（表示・その条件を外した検索）. */
  def chips(q: SearchQuery): List[(String, SearchQuery)] = {
    def each(vs: List[String],
             label: String => String,
             drop: List[String] => SearchQuery): List[(String, SearchQuery)] =
      vs.zipWithIndex.map((v, i) => label(v) -> drop(vs.patch(i, Nil, 1)))
    each(q.from, "差出人: " + _, v => q.copy(from = v)) ++
      each(q.to, "宛先: " + _, v => q.copy(to = v)) ++
      each(q.subject, "件名: " + _, v => q.copy(subject = v)) ++
      each(q.words, "「" + _ + "」を含む", v => q.copy(words = v)) ++
      each(q.exclude, "「" + _ + "」を含まない", v => q.copy(exclude = v)) ++
      List(
        q.hasAttachment.collect { case true => "添付あり" -> q.copy(hasAttachment = None) },
        q.unread.map(u => (if (u) "未読" else "既読") -> q.copy(unread = None)),
        q.starred.map(s => (if (s) "スター付き" else "スターなし") -> q.copy(starred = None)),
        q.snoozed.collect { case true => "スヌーズ中" -> q.copy(snoozed = None) },
        q.in.map(v => (if (v.equalsIgnoreCase(SearchQuery.Anywhere)) "ゴミ箱・迷惑メールも" else s"場所: $v") -> q.copy(in = None)),
        q.after.map(d => s"$d 以降" -> q.copy(after = None)),
        q.before.map(d => s"${shift(d, -1)} まで" -> q.copy(before = None)),
        q.newerThan.map(v => s"${period(v)}以内" -> q.copy(newerThan = None)),
        q.olderThan.map(v => s"${period(v)}より前" -> q.copy(olderThan = None)),
        q.larger.map(v => s"${v}B より大きい" -> q.copy(larger = None)),
        q.smaller.map(v => s"${v}B より小さい" -> q.copy(smaller = None))
      ).flatten
  }

  /** 7d → 7 日、3m → 3 か月. */
  def period(v: String): String = {
    val n = v.dropRight(1)
    v.lastOption match {
      case Some('d') => s"$n 日"
      case Some('w') => s"$n 週間"
      case Some('m') => s"$n か月"
      case Some('y') => s"$n 年"
      case _ => v
    }
  }

  // ---------------------------------------------------------------- 保存した検索

  def save(q: String): Unit = if (q.trim.nonEmpty) {
    Dialog.prompt("保存する検索の名前（サイドバーに出ます）", "", "保存") { name =>
      if (name.trim.nonEmpty)
        Store.updateSavedSearches(l => l.filterNot(_.name == name.trim) :+ SavedSearchDto(name.trim, q.trim))(
          Toasts.show("検索を保存しました")
        )
    }
  }

  def remove(v: SavedSearchDto): Unit = Dialog.confirm(s"保存した検索「${v.name}」を削除しますか？", "削除") {
    Store.updateSavedSearches(_.filterNot(_ == v))()
  }

  // ---------------------------------------------------------------- 振り分け

  /** 振り分けの規則の作成を、この条件を入れた状態で開く. */
  def toFilter(q: String): Unit = { panel := false; Router.go("/settings?tab=filters&rule=" + Api.enc(q)) }

  /** 検索の条件を、振り分けの規則の条件にする（振り分けで扱えないもの＝日付・大きさ・既読などは使わない）. */
  def ruleConditions(q: SearchQuery): List[RuleConditionDto] = {
    def c(f: String, op: String)(v: String) = RuleConditionDto(f, op, v, None)
    q.from.map(c(RuleField.From, RuleOp.Contains)) ++ q.to.map(c(RuleField.Recipient, RuleOp.Contains)) ++
      q.subject.map(c(RuleField.Subject, RuleOp.Contains)) ++ q.words.map(c(RuleField.Body, RuleOp.Contains)) ++
      q.exclude.map(c(RuleField.Body, RuleOp.NotContains))
  }
}
