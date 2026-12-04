package skereru.shared

/**
 * 検索の構文（Gmail に近い）. サーバー（core の MailQuery）と画面の検索パネルで、同じ読み方・書き方をする.
 *
 * {{{
 * from:a  to:b（To・Cc）  subject:c  -語（含まない）  "空白を含む語"
 * has:attachment  is:unread / is:read  is:starred / is:unstarred  is:snoozed
 * in:受信トレイ（メールボックス）  in:anywhere（ゴミ箱・迷惑メールも探す）
 * after:2026-01-01  before:2026-02-01（その日より前）  newer_than:7d / older_than:1y（d・w・m・y）
 * larger:1M  smaller:100K（K・M・G）
 * }}}
 *
 * 日付は "yyyy-MM-dd" の文字列のまま持つ（Scala.js で java.time を使わないため）. 大きさ・期間も書いたままの文字列で持ち、
 * 数に直すのは [[SearchQuery.bytes]]・[[SearchQuery.days]].
 */
final case class SearchQuery(words: List[String] = Nil,
                             exclude: List[String] = Nil,
                             from: List[String] = Nil,
                             to: List[String] = Nil,
                             subject: List[String] = Nil,
                             hasAttachment: Option[Boolean] = None,
                             unread: Option[Boolean] = None,
                             starred: Option[Boolean] = None,
                             snoozed: Option[Boolean] = None,
                             in: Option[String] = None,
                             after: Option[String] = None,
                             before: Option[String] = None,
                             newerThan: Option[String] = None,
                             olderThan: Option[String] = None,
                             larger: Option[String] = None,
                             smaller: Option[String] = None) {

  /** 検索欄に書く文字列に戻す（parse で同じものに戻る）. */
  def render: String = {
    import SearchQuery.quote
    def kv(k: String, v: String) = s"$k:${quote(v)}"
    val flags = List(
      hasAttachment.collect { case true => "has:attachment" },
      unread.map(u => if (u) "is:unread" else "is:read"),
      starred.map(s => if (s) "is:starred" else "is:unstarred"),
      snoozed.collect { case true => "is:snoozed" }
    ).flatten
    val opts = List(
      "in" -> in,
      "after" -> after,
      "before" -> before,
      "newer_than" -> newerThan,
      "older_than" -> olderThan,
      "larger" -> larger,
      "smaller" -> smaller
    ).flatMap((k, v) => v.map(kv(k, _)))
    (from.map(kv("from", _)) ++ to.map(kv("to", _)) ++ subject.map(kv("subject", _)) ++ flags ++ opts ++
      words.map(quote) ++ exclude.map("-" + quote(_))).mkString(" ")
  }

  def isEmpty: Boolean = render.isEmpty
}

object SearchQuery {

  /** 空白を含む値は "…" で囲む. */
  def quote(v: String): String = if (v.exists(_.isWhitespace)) "\"" + v.replace("\"", "") + "\"" else v

  /** 語に分ける（"…" で囲めば空白を含められる. -"…" で、空白を含む語を除ける）. */
  def tokens(q: String): List[String] =
    """(-?\S+:"[^"]*"|-?"[^"]*"|\S+)""".r.findAllIn(q).toList.map(_.replace("\"", ""))

  private val DatePattern = """\d{4}[-/]\d{1,2}[-/]\d{1,2}""".r

  /** 2026/1/5 も 2026-01-05 にそろえる. 日付として読めなければ None. */
  def normalizeDate(v: String): Option[String] = Option.when(DatePattern.matches(v)) {
    val p = v.split("[-/]")
    f"${p(0).toInt}%04d-${p(1).toInt}%02d-${p(2).toInt}%02d"
  }

  /** 1M・100K などをバイト数にする. */
  def bytes(s: String): Option[Long] = {
    val t = s.trim.toUpperCase.stripSuffix("B")
    val (num, mul) = t.lastOption match {
      case Some('K') => (t.dropRight(1), 1024L)
      case Some('M') => (t.dropRight(1), 1024L * 1024)
      case Some('G') => (t.dropRight(1), 1024L * 1024 * 1024)
      case _ => (t, 1L)
    }
    num.toDoubleOption.filter(_ >= 0).map(d => (d * mul).toLong)
  }

  /** 7d・2w・3m・1y を日数にする（月は 30 日、年は 365 日）. */
  def days(s: String): Option[Int] = {
    val t = s.trim.toLowerCase
    val mul = t.lastOption match {
      case Some('d') => Some(1)
      case Some('w') => Some(7)
      case Some('m') => Some(30)
      case Some('y') => Some(365)
      case _ => None
    }
    mul.flatMap(m => t.dropRight(1).toIntOption.filter(_ > 0).map(_ * m))
  }

  def parse(q: String): SearchQuery =
    tokens(q).foldLeft(SearchQuery()) { (m, t) =>
      val i = t.indexOf(':')
      val (k, v) = if (i > 0) (t.substring(0, i).toLowerCase, t.substring(i + 1)) else ("", t)
      def word = if (t.startsWith("-") && t.length > 1) m.copy(exclude = m.exclude :+ t.drop(1))
      else m.copy(words = m.words :+ t)
      k match {
        case "from" if v.nonEmpty => m.copy(from = m.from :+ v)
        case "to" if v.nonEmpty => m.copy(to = m.to :+ v)
        case "subject" if v.nonEmpty => m.copy(subject = m.subject :+ v)
        case "has" if v.equalsIgnoreCase("attachment") => m.copy(hasAttachment = Some(true))
        case "is" =>
          v.toLowerCase match {
            case "unread" => m.copy(unread = Some(true))
            case "read" => m.copy(unread = Some(false))
            case "starred" => m.copy(starred = Some(true))
            case "unstarred" => m.copy(starred = Some(false))
            case "snoozed" => m.copy(snoozed = Some(true))
            case _ => word
          }
        case "in" if v.nonEmpty => m.copy(in = Some(v))
        case "after" if normalizeDate(v).isDefined => m.copy(after = normalizeDate(v))
        case "before" if normalizeDate(v).isDefined => m.copy(before = normalizeDate(v))
        case "newer_than" if days(v).isDefined => m.copy(newerThan = Some(v.toLowerCase))
        case "older_than" if days(v).isDefined => m.copy(olderThan = Some(v.toLowerCase))
        case "larger" if bytes(v).isDefined => m.copy(larger = Some(v.toUpperCase))
        case "smaller" if bytes(v).isDefined => m.copy(smaller = Some(v.toUpperCase))
        case _ => if (t.nonEmpty) word else m
      }
    }

  /** in:anywhere（ゴミ箱・迷惑メールも探す）. */
  val Anywhere = "anywhere"
}
