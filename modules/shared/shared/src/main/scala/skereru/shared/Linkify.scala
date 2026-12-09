package skereru.shared

/**
 * テキストのメールの本文から URL を見つけ、文字とリンクに分ける（画面でリンクにするため）.
 * 対象は http://・https:// と、www. で始まるもの（https:// を補う）. 末尾の句読点・閉じ括弧はリンクに含めない.
 */
object Linkify {

  enum Segment {
    case Text(text: String)
    case Link(text: String, href: String)
  }

  // URL に使える文字（RFC 3986 の文字と %）。日本語の文字・全角の記号・空白・引用符・<> で止める
  private val Url = """(?i)\b(?:https?://|www\.)[A-Za-z0-9\-._~:/?#\[\]@!$&'()*+,;=%]+""".r

  // 末尾に付いていたら外す文字（文の区切りとして使われることが多いもの）
  private val TrailingPunct = ".,;:!?'"

  def segments(text: String): List[Segment] = {
    val out = List.newBuilder[Segment]
    var pos = 0
    Url.findAllMatchIn(text).foreach { m =>
      val url = trim(m.matched)
      // http:// だけ、www. だけのように中身がないものは飛ばす
      val host = url.replaceFirst("(?i)^(https?://)?(www\\.)?", "")
      if (host.nonEmpty) {
        if (m.start > pos) out += Segment.Text(text.substring(pos, m.start))
        val href = if (url.toLowerCase.startsWith("www.")) "https://" + url else url
        out += Segment.Link(url, href)
        pos = m.start + url.length
      }
    }
    if (pos < text.length) out += Segment.Text(text.substring(pos))
    out.result()
  }

  /** 末尾の句読点と、対応していない閉じ括弧を外す. */
  private def trim(url: String): String = {
    var u = url
    var changed = true
    while (changed && u.nonEmpty) {
      changed = false
      val c = u.last
      if (TrailingPunct.contains(c)) { u = u.dropRight(1); changed = true }
      else if (closeOf.contains(c) && u.count(_ == closeOf(c)) < u.count(_ == c)) { u = u.dropRight(1); changed = true }
    }
    u
  }

  private val closeOf = Map(')' -> '(', ']' -> '[')
}
