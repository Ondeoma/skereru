package skereru.core

import java.net.InetAddress

/**
 * 迷惑メールの判定に使う材料（受信時に集めたもの）。
 * uriblHits は (ドメイン, ゾーン)。protectedDomains は似せられると困るドメイン（自分たちのドメイン・取引先など）。
 */
final case class SpamInput(msg: Array[Byte],
                           root: MimePart,
                           ip: Option[InetAddress],
                           helo: String,
                           reverseName: Option[String],
                           mailFrom: String,
                           spf: SpfResult,
                           dkim: List[DkimResult],
                           dmarc: DmarcResult,
                           dnsblHits: List[String],
                           bayes: Option[Double],
                           claimsLocalDomain: Boolean,
                           virus: Option[String],
                           now: java.time.Instant,
                           uriblHits: List[(String, String)] = Nil,
                           protectedDomains: Set[String] = Set.empty)

final case class SpamHit(rule: String, score: Double, description: String)

enum SpamAction {
  case Deliver, Junk, Reject
}

final case class SpamVerdict(score: Double, hits: List[SpamHit], action: SpamAction) {
  def summary: String = hits.map(h => f"${h.rule}=${h.score}%.1f").mkString(" ")

  /** なりすましの印（このサーバーのドメインを名乗る未認証のメール・DMARC の fail）があるか。 */
  def spoofed: Boolean = hits.exists(h => SpamVerdict.SpoofRules(h.rule))
}

object SpamVerdict {
  private val SpoofRules = Set("SPOOFED_LOCAL_DOMAIN", "DMARC_REJECT", "DMARC_QUARANTINE", "DMARC_FAIL_NONE")
}

final case class SpamThresholds(junk: Double = 5.0, reject: Double = 15.0)
