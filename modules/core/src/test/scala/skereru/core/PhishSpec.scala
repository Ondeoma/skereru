package skereru.core

import java.nio.charset.StandardCharsets.UTF_8
import java.time.{Instant, ZoneId}

class PhishSpec extends munit.FunSuite {

  private def bytes(s: String) = s.replace("\n", "\r\n").getBytes(UTF_8)

  private val protectedDomains = Set("example.co.jp", "example-bank.example")

  private def kind(d: String) = Lookalike.find(d, protectedDomains).map(_.kind)

  test("よく似たドメイン: 見た目の似た文字・1 文字違い・末尾だけ違うもの") {
    assertEquals(kind("exarnple.co.jp"), Some(LookalikeKind.Homoglyph)) // rn と m
    assertEquals(kind("examplebank.example"), Some(LookalikeKind.Homoglyph)) // ハイフンを抜いたもの
    assertEquals(kind("exampie-bank.example"), Some(LookalikeKind.Homoglyph)) // i と l
    assertEquals(kind(java.net.IDN.toASCII("ex\u0430mple.co.jp")), Some(LookalikeKind.Homoglyph)) // キリル文字の а
    assertEquals(kind("exanple.co.jp"), Some(LookalikeKind.Typo))
    assertEquals(kind("example-bnak.example"), Some(LookalikeKind.Typo)) // 隣と入れ替え
    assertEquals(kind("example.com"), Some(LookalikeKind.OtherSuffix))
    assertEquals(kind("mail.exanple.co.jp"), Some(LookalikeKind.Typo)) // サブドメインも組織ドメインで比べる
  }

  test("よく似たドメイン: 守るドメインそのもの・サブドメイン・関係のないドメインは似ているとしない") {
    assertEquals(kind("example.co.jp"), None)
    assertEquals(kind("mail.example.co.jp"), None)
    assertEquals(kind("google.com"), None)
    assertEquals(Lookalike.find("abcd.jp", Set("abce.jp")), None) // 短い名前の 1 文字違いは別の会社が多い
  }

  test("リンクの文字に見えるホスト名") {
    assertEquals(Urls.hostInText("https://www.example-bank.example/login"), Some("example-bank.example"))
    assertEquals(Urls.hostInText("example-bank.example"), Some("example-bank.example"))
    assertEquals(Urls.hostInText("こちらをクリック"), None)
    assertEquals(
      Urls.orgDomains(List("https://a.b.example.co.jp/x", "http://1.2.3.4/", "https://x.example.co.jp/")),
      List("example.co.jp")
    )
  }

  private def input(msg: String, dkim: List[DkimResult] = Nil) = {
    val m = bytes(msg)
    SpamInput(
      m,
      Mime.parse(m),
      None,
      "mail.sender.example",
      Some("mail.sender.example"),
      "bounce@sender.example",
      SpfResult.Pass,
      dkim,
      DmarcResult("pass", "none", "sender.example"),
      Nil,
      None,
      claimsLocalDomain = false,
      virus = None,
      now = Instant.now(),
      protectedDomains = protectedDomains
    )
  }
  private val date = Dates.rfc5322(Instant.now(), ZoneId.of("Asia/Tokyo"))
  private def html(from: String, body: String) =
    s"From: $from\nTo: a@example.co.jp\nSubject: s\nMessage-ID: <1@x>\nDate: $date\nContent-Type: text/html; charset=utf-8\n\n$body\n"
  private def rules(in: SpamInput) = SpamRules.evaluate(in, SpamThresholds()).hits.map(_.rule)

  test("フィッシング: 見た目と行き先が違うリンク・よく似た差出人とリンク先") {
    val r = rules(input(html(
      "Bank <info@exarnple-bank.example>",
      """<a href="https://login.evil.example/x">https://www.example-bank.example/login</a> <a href="https://example-bnak.example/">here</a>"""
    )))
    assert(r.contains("LINK_TEXT_MISMATCH"), r)
    assert(r.contains("FROM_LOOKALIKE_DOMAIN"), r)
    assert(r.contains("URI_LOOKALIKE_DOMAIN"), r)
  }

  test("フィッシング: 差出人が自分のドメインを表示して計測用の URL を経由させるもの（From と揃った DKIM）は外す") {
    val msg =
      html("News <news@shop.example>", """<a href="https://click.mailer.example/abc">https://shop.example/sale</a>""")
    assert(rules(input(msg)).contains("LINK_TEXT_MISMATCH"))
    val signed = List(DkimResult("shop.example", "s1", "pass", ""))
    assert(!rules(input(msg, signed)).contains("LINK_TEXT_MISMATCH"))
    assert(!rules(input(html("x <x@example.co.jp>", """<a href="https://example.co.jp/a">example.co.jp</a>""")))
      .exists(_.contains("LOOKALIKE")))
  }

  test("フィッシング: URIBL に載っているドメインはゾーンごとに 1 回数える") {
    val in = input(html("x <x@sender.example>", "hi")).copy(uriblHits =
      List("evil.example" -> "dbl.example", "bad.example" -> "dbl.example", "evil.example" -> "uribl.example")
    )
    val v = SpamRules.evaluate(in, SpamThresholds())
    assertEquals(v.hits.count(_.rule == "URIBL"), 2)
    assertEquals(v.action, SpamAction.Junk)
  }

  test("URIBL: 1 つのゾーンに載っただけで、SPF・DKIM・DMARC が通っていても迷惑メールにする（認証の減点を付けない）") {
    val signed = List(DkimResult("sender.example", "s1", "pass", ""))
    val msg = s"From: x <x@sender.example>\nTo: a@example.co.jp\nSubject: s\nMessage-ID: <1@x>\nDate: $date\n" +
      "Content-Type: text/plain; charset=utf-8\n\nhi\n"
    val clean = SpamRules.evaluate(input(msg, signed), SpamThresholds())
    assert(clean.hits.map(_.rule).toSet.subsetOf(SpamRules.AuthCredits), clean.hits)
    assertEquals(clean.action, SpamAction.Deliver)
    val listed = SpamRules.evaluate(
      input(msg, signed).copy(uriblHits = List("evil.example" -> "multi.surbl.org")),
      SpamThresholds()
    )
    assertEquals(listed.hits.map(_.rule), List("URIBL"))
    assertEquals(listed.score, 5.0)
    assertEquals(listed.action, SpamAction.Junk)
  }

  test("URIBL に問い合わせるドメイン: 差出人・返信先・リンク先の組織ドメイン") {
    val m = bytes(
      "From: a@mail.sender.example\nReply-To: b@reply.example\nTo: x@y.example\nSubject: s\n\nsee https://www.link.example/a and http://10.0.0.1/\n"
    )
    assertEquals(SpamRules.uriblCandidates(m, Mime.parse(m)), List("sender.example", "reply.example", "link.example"))
  }
}
