package skereru.web

/** 添付ファイルをブラウザで表示できるか（種類と、種類が分からないときは拡張子で決める）. */
object Preview {

  enum Kind {
    case Image, Pdf, Text, Audio, Video
  }

  private val byExt: Map[String, String] = Map(
    "png" -> "image/png",
    "jpg" -> "image/jpeg",
    "jpeg" -> "image/jpeg",
    "gif" -> "image/gif",
    "webp" -> "image/webp",
    "svg" -> "image/svg+xml",
    "bmp" -> "image/bmp",
    "pdf" -> "application/pdf",
    "txt" -> "text/plain",
    "csv" -> "text/csv",
    "log" -> "text/plain",
    "md" -> "text/plain",
    "json" -> "application/json",
    "mp3" -> "audio/mpeg",
    "m4a" -> "audio/mp4",
    "wav" -> "audio/wav",
    "mp4" -> "video/mp4",
    "webm" -> "video/webm",
    "mov" -> "video/quicktime"
  )

  /** 表示に使う種類（メールに書かれた種類があいまいなら、拡張子から決める）. */
  def contentType(ct: String, filename: String): String = {
    val c = ct.toLowerCase.takeWhile(_ != ';').trim
    if (c.isEmpty || c == "application/octet-stream" || c == "application/x-download")
      byExt.getOrElse(filename.toLowerCase.split('.').lastOption.getOrElse(""), c)
    else c
  }

  def kind(ct: String, filename: String): Option[Kind] = contentType(ct, filename) match {
    // 画像は <img> で表示するので、SVG の中のスクリプトは動かない
    case c if c.startsWith("image/") => Some(Kind.Image)
    case "application/pdf" => Some(Kind.Pdf)
    case c if c.startsWith("text/") || c == "application/json" => Some(Kind.Text)
    case c if c.startsWith("audio/") => Some(Kind.Audio)
    case "video/mp4" | "video/webm" | "video/quicktime" => Some(Kind.Video)
    case _ => None
  }

  def canPreview(ct: String, filename: String): Boolean = kind(ct, filename).isDefined
}
