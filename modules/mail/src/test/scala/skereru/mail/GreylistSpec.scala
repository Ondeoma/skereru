package skereru.mail

import munit.FunSuite
import skereru.shared.AuthResultDto

/** グレイリストの判断（DB も DNS も使わない）。 */
class GreylistSpec extends FunSuite {
  import Greylist.Decision.*

  test("信用してよい組織: 宛先と同じ組織・守るドメイン・飛ばす一覧. ほかは信用しない") {
    def t(sender: String, rcpt: String, prot: Set[String] = Set.empty, skip: Set[String] = Set.empty) =
      Greylist.trustedOrg(sender, rcpt, prot, skip)
    assert(t("example.co.jp", "in.example.co.jp"), "自社の Google Workspace から自社の受信のドメインへ")
    assert(t("mail.example.co.jp", "example.co.jp"))
    assert(!t("example.com", "in.example.co.jp"))
    assert(t("example.com", "in.example.co.jp", prot = Set("example.com")))
    assert(t("send.partner.example.jp", "in.example.co.jp", skip = Set("partner.example.jp")))
    assert(!t("partner.example.jp.evil.example", "in.example.co.jp", skip = Set("partner.example.jp")))
    assert(!t("", "in.example.co.jp"))
  }

  test("RCPT の時点: 信用できる SPF pass は飛ばす. 記録で通っていれば通す. SPF pass は DATA の後まで待つ. ほかは断る") {
    var read = 0
    def rec(v: Boolean) = { read += 1; v }
    assertEquals(Greylist.decide(spfPass = true, trusted = true, rec(false)), Skip)
    assertEquals(read, 0, "飛ばすときは記録を読まない（初めての組み合わせとして書かない）")
    assertEquals(Greylist.decide(spfPass = true, trusted = false, rec(true)), Pass)
    assertEquals(Greylist.decide(spfPass = false, trusted = false, rec(true)), Pass)
    assertEquals(Greylist.decide(spfPass = true, trusted = false, rec(false)), Defer)
    assertEquals(Greylist.decide(spfPass = false, trusted = true, rec(false)), Reject, "SPF が通らなければ自社の名前でも断る")
    assertEquals(Greylist.decide(spfPass = false, trusted = false, rec(false)), Reject)
  }

  test("DATA の後: DMARC か DKIM が pass なら送信元を確かめられたとする") {
    def a(dkim: String, dmarc: String) = Greylist.authenticated(AuthResultDto("pass (smtp.mailfrom=a@b)", dkim, dmarc))
    assert(a("pass (d=example.com)", "none (p=none header.from=example.com)"))
    assert(a("none", "pass (p=reject header.from=example.com)"))
    assert(!a("fail (d=example.com)", "fail (p=none header.from=example.com)"))
    assert(!a("none", "none (p=none header.from=example.com)"))
  }
}
