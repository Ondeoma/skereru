package skereru.core

import skereru.shared.Linkify
import skereru.shared.Linkify.Segment.{Link, Text}

class LinkifySpec extends munit.FunSuite {

  private def links(s: String) = Linkify.segments(s).collect { case Link(t, h) => (t, h) }

  test("http・https・www. の URL をリンクにし、前後の文字はそのまま残す") {
    assertEquals(
      Linkify.segments("詳しくは https://example.com/a?b=1&c=2#x をご覧ください。\n次の行"),
      List(
        Text("詳しくは "),
        Link("https://example.com/a?b=1&c=2#x", "https://example.com/a?b=1&c=2#x"),
        Text(" をご覧ください。\n次の行")
      )
    )
    assertEquals(links("http://localhost:8095/x"), List(("http://localhost:8095/x", "http://localhost:8095/x")))
    assertEquals(links("www.example.co.jp/path"), List(("www.example.co.jp/path", "https://www.example.co.jp/path")))
    assertEquals(links("HTTPS://Example.com"), List(("HTTPS://Example.com", "HTTPS://Example.com")))
  }

  test("日本語の文字・括弧・句読点・引用符の前で止める") {
    assertEquals(links("URL：https://example.com/aです"), List(("https://example.com/a", "https://example.com/a")))
    assertEquals(links("（https://example.com/a）"), List(("https://example.com/a", "https://example.com/a")))
    assertEquals(links("(https://example.com/a)."), List(("https://example.com/a", "https://example.com/a")))
    assertEquals(links("see https://example.com/a, and"), List(("https://example.com/a", "https://example.com/a")))
    assertEquals(links("\"https://example.com/a\""), List(("https://example.com/a", "https://example.com/a")))
    assertEquals(links("<https://example.com/a>"), List(("https://example.com/a", "https://example.com/a")))
    // URL の中で対応している括弧は残す
    assertEquals(
      links("https://en.wikipedia.org/wiki/Scala_(programming_language)"),
      List((
        "https://en.wikipedia.org/wiki/Scala_(programming_language)",
        "https://en.wikipedia.org/wiki/Scala_(programming_language)"
      ))
    )
  }

  test("URL でないもの・中身のないものはリンクにしない") {
    assertEquals(links("javascript:alert(1) ftp://x.example mailto:a@example.com"), Nil)
    assertEquals(links("https:// と www. だけ"), Nil)
    assertEquals(links("xhttps://example.com"), Nil)
    assertEquals(Linkify.segments(""), Nil)
    assertEquals(Linkify.segments("リンクなし"), List(Text("リンクなし")))
  }

  test("複数の URL と、文字をつなぐと元の本文に戻る") {
    val s = "A https://a.example/1 B www.b.example C\nhttps://c.example/x."
    val segs = Linkify.segments(s)
    assertEquals(links(s).map(_._1), List("https://a.example/1", "www.b.example", "https://c.example/x"))
    assertEquals(segs.map { case Link(t, _) => t; case Text(t) => t }.mkString, s)
  }
}
