package skereru.core

import skereru.shared.SearchQuery

/**
 * 画面・API の検索の条件. 構文の読み方は [[SearchQuery]]（画面と共有）で、ここでは日付・大きさ・期間を値に直す.
 */
final case class MailQuery(
  words: List[String],
  from: List[String],
  to: List[String],
  subject: List[String],
  hasAttachment: Option[Boolean],
  unread: Option[Boolean],
  starred: Option[Boolean],
  in: Option[String],
  before: Option[java.time.LocalDate],
  after: Option[java.time.LocalDate],
  larger: Option[Long],
  smaller: Option[Long],
  /** is:snoozed（スヌーズ中のものだけ）。指定がなければスヌーズ中のものは出さない。 */
  snoozed: Option[Boolean] = None,
  /** -語（含まない語）. */
  exclude: List[String] = Nil,
  /** newer_than:（この日数より新しい）・older_than:（この日数より古い）. */
  newerDays: Option[Int] = None,
  olderDays: Option[Int] = None) {

  /** in:anywhere（ゴミ箱・迷惑メールも探す）. */
  def anywhere: Boolean = in.exists(_.equalsIgnoreCase(SearchQuery.Anywhere))

  /** 探すメールボックスの名前（in: のうち anywhere 以外）. */
  def inBox: Option[String] = in.filterNot(_ => anywhere)
}

object MailQuery {

  def parse(q: String): MailQuery = from(SearchQuery.parse(q))

  def from(s: SearchQuery): MailQuery = {
    def date(v: Option[String]) = v.flatMap(d => scala.util.Try(java.time.LocalDate.parse(d)).toOption)
    MailQuery(
      words = s.words,
      from = s.from,
      to = s.to,
      subject = s.subject,
      hasAttachment = s.hasAttachment,
      unread = s.unread,
      starred = s.starred,
      in = s.in,
      before = date(s.before),
      after = date(s.after),
      larger = s.larger.flatMap(SearchQuery.bytes),
      smaller = s.smaller.flatMap(SearchQuery.bytes),
      snoozed = s.snoozed,
      exclude = s.exclude,
      newerDays = s.newerThan.flatMap(SearchQuery.days),
      olderDays = s.olderThan.flatMap(SearchQuery.days)
    )
  }
}
