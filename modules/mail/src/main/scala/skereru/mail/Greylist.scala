package skereru.mail

import skereru.core.OrgDomain
import skereru.shared.AuthResultDto

/**
 * グレイリストの判断。
 * 一時拒否は、送り直してこない迷惑メールを減らすためのもので、送信元を確かめられる正規のメールまで遅らせない。
 *   - SPF が pass で、差出人の組織ドメインが宛先と同じ組織・守るドメイン（PROTECTED_DOMAINS）・
 *     飛ばす一覧（GREYLIST_SKIP_DOMAINS）のどれかなら、グレイリストをかけない（Skip）。
 *   - 記録で通っていれば通す（Pass）。
 *   - 通っていない組み合わせでも、SPF が pass なら DATA の後まで待つ（Defer）。本文の DKIM・DMARC が通れば受け取り、
 *     通らなければそこで一時拒否する。RCPT の時点では DKIM を見られないため。
 *   - SPF が pass でなければ、RCPT の時点で一時拒否する（Reject. 本文を受け取らない）。
 */
object Greylist {

  enum Decision {
    case Skip, Pass, Defer, Reject
  }

  /** 差出人の組織ドメインが、信用してよい組織か（宛先と同じ組織・守るドメイン・飛ばす一覧）. */
  def trustedOrg(senderDomain: String, rcptDomain: String, protectedDomains: Set[String], skipDomains: Set[String])
    : Boolean = {
    val org = OrgDomain.of(senderDomain)
    org.nonEmpty &&
    (org == OrgDomain.of(rcptDomain) || (protectedDomains ++ skipDomains).map(OrgDomain.of).contains(org))
  }

  /** RCPT の時点の判断. passed は記録で通っているか（recorded を呼んだときだけ使う）. */
  def decide(spfPass: Boolean, trusted: Boolean, passed: => Boolean): Decision =
    if spfPass && trusted then Decision.Skip
    else if passed then Decision.Pass
    else if spfPass then Decision.Defer
    else Decision.Reject

  /** DATA の後: 送信元を確かめられたか（DMARC が pass か、DKIM の署名が通っている. SPF は Defer の時点で pass）. */
  def authenticated(auth: AuthResultDto): Boolean =
    auth.dmarc.startsWith("pass") || auth.dkim.startsWith("pass")
}
