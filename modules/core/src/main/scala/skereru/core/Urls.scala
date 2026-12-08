package skereru.core

/** URL の抜き出し。 */
object Urls {
  val Shorteners = Set(
    "bit.ly",
    "tinyurl.com",
    "t.co",
    "goo.gl",
    "ow.ly",
    "is.gd",
    "buff.ly",
    "rebrand.ly",
    "cutt.ly",
    "shorturl.at",
    "x.gd"
  )
  private val Re = """https?://[^\s<>"')\]]+""".r
  def find(text: String): List[String] = Re.findAllIn(text).take(500).toList
  def host(u: String): Option[String] =
    scala.util.Try(java.net.URI.create(u).getHost).toOption.flatMap(Option(_)).map(_.toLowerCase)

  private val IpHost = """^\[?[0-9a-f:.]+\]?$""".r

  /** URL の組織ドメインの一覧（重複なし・IP アドレスの URL は除く。URIBL・似たドメインの判定に使う）。 */
  def orgDomains(urls: List[String], limit: Int = 20): List[String] =
    urls.iterator.flatMap(host).filterNot(h => IpHost.matches(h) || !h.contains('.')).map(OrgDomain.of).distinct
      .take(limit).toList

  private val DomainLike =
    """(?i)(?:https?://)?((?:[a-z0-9\u0080-\uffff](?:[a-z0-9\u0080-\uffff-]*[a-z0-9\u0080-\uffff])?\.)+[a-z\u0080-\uffff]{2,})(?:[/:?#]\S*)?""".r

  /** リンクの文字がドメインや URL に見えるなら、そのホスト名。 */
  def hostInText(text: String): Option[String] = text.trim match {
    case DomainLike(h) => Some(h.toLowerCase.stripPrefix("www."))
    case _ => None
  }
}
