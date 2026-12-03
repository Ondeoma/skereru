package skereru.mail

import munit.FunSuite

/** JNDI が返す TXT の文字列のつなぎ方（DB も DNS も使わない）。 */
class JndiDnsSpec extends FunSuite {

  test("引用符で囲まれた部分と、囲まれていない部分をつなぐ（長い DKIM の値）") {
    assertEquals(
      JndiDns.joinTxt("\"v=DKIM1; k=rsa; p=MIIBIj\" 6+EP+SwaOjQ0nLRs/2yIYUFYBKSwIDAQAB"),
      "v=DKIM1; k=rsa; p=MIIBIj6+EP+SwaOjQ0nLRs/2yIYUFYBKSwIDAQAB"
    )
  }

  test("両方が囲まれている・1 つだけ・囲まれていない") {
    assertEquals(JndiDns.joinTxt("\"v=spf1 mx\" \" -all\""), "v=spf1 mx -all")
    assertEquals(JndiDns.joinTxt("\"v=DMARC1; p=none\""), "v=DMARC1; p=none")
    assertEquals(JndiDns.joinTxt("google-site-verification=abc"), "google-site-verification=abc")
  }

  test("引用符と逆スラッシュのエスケープを戻す") {
    assertEquals(JndiDns.joinTxt("\"a \\\"b\\\" c\\\\d\""), "a \"b\" c\\d")
  }
}
