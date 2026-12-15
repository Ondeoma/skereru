package skereru.mail

import sbirds.net.NetGuard
import skereru.core.SpamThresholds

import java.net.InetAddress
import java.time.ZoneId

/** 外への送信を中継するサーバー（ポート25が使えない環境向け）。tls: starttls | ssl | none */
final case class RelayConfig(host: String, port: Int, tls: String, user: Option[String], password: Option[String])

/** メールのプロトコルと配送の設定。ポートが None ならその待ち受けをしない。 */
final case class MailConfig(
  hostname: String,
  bind: String = "0.0.0.0",
  smtpPort: Option[Int] = Some(25),
  submissionPort: Option[Int] = Some(587),
  smtpsPort: Option[Int] = Some(465),
  imapPort: Option[Int] = Some(143),
  imapsPort: Option[Int] = Some(993),
  pop3Port: Option[Int] = Some(110),
  pop3sPort: Option[Int] = Some(995),
  maxMessageBytes: Long = 50L * 1024 * 1024,
  maxRecipients: Int = 100,
  maxRecipientsPerHour: Int = 1000,
  defaultQuotaBytes: Long = 10L * 1024 * 1024 * 1024,
  thresholds: SpamThresholds = SpamThresholds(),
  dnsServers: List[String] = Nil,
  /**
   * 管理画面の「DNS の設定」で、今の値を確かめるのに使う DNS サーバー。インターネットから見える値を確かめるため、
   * 既定は公開のリゾルバー（社内リゾルバーは、社内向けの上書きや古い答えを返すことがある）。空なら OS の設定を使う。
   */
  dnsCheckServers: List[String] = MailConfig.PublicResolvers,
  dnsblZones: List[String] = Nil,
  uriblZones: List[String] = Nil,
  protectedDomains: Set[String] = Set.empty,
  greylist: Boolean = false,
  greylistDelaySecs: Int = 60,
  /** SPF が pass ならグレイリストをかけない差出人の組織ドメイン（GREYLIST_SKIP_DOMAINS. よくやりとりする相手など）. */
  greylistSkipDomains: Set[String] = Set.empty,
  /** ClamAV（CLAMAV・CLAMAV_MAX_MB）。メールでは clamd につながらなくても受け取る（CLAMAV_ON_FAIL は見ない）。 */
  clamav: Option[sbirds.storage.ScanConfig] = None,
  relay: Option[RelayConfig] = None,
  /** 平文の接続での認証を許す（開発用。本番では false）。 */
  allowPlainAuth: Boolean = false,
  /** PROXY プロトコルを受け付ける接続元（ロードバランサー）。 */
  proxyFrom: List[(InetAddress, Int)] = Nil,
  maxConnections: Int = 2000,
  maxConnectionsPerIp: Int = 30,
  /** 外へ送るときに相手の証明書を確かめる（false なら暗号化だけ）。 */
  outboundVerifyTls: Boolean = false,
  /** 外へ送るときに TLS を必須にする（相手が STARTTLS に対応していなければ送らない）。 */
  outboundRequireTls: Boolean = false,
  /** 外への送信・IMAP の取り込みで、社内のネットワーク（プライベートのアドレス）にもつなぐ（試験環境用。ループバック・リンクローカルは断る）。 */
  outboundAllowPrivate: Boolean = false,
  queueLifetimeHours: Int = 120,
  /** 置かれたままのメールからベイズを自動で学習する（BAYES_AUTOLEARN. 既定 true）. */
  bayesAutoLearn: Boolean = true,
  junkRetentionDays: Int = 30,
  trashRetentionDays: Int = 30,
  zone: ZoneId = ZoneId.of("Asia/Tokyo"),
  imapIdlePollMs: Int = 2000,
  /** つないだままの IMAP のセッションで、利用者がまだ使えるか（無効にした・IdP で止めた）を確かめ直す間隔（ミリ秒）。 */
  userRecheckMs: Int = 60_000,
  version: String = "0.1.0") {

  /** 外への接続（送信の MX・取り込みの IMAP）で、つないでよいアドレス。 */
  def outboundPolicy: NetGuard.Policy =
    if outboundAllowPrivate then NetGuard.Policy(NetGuard.Allow.Private) else NetGuard.Policy.publicOnly
}

object MailConfig {
  val PublicResolvers: List[String] = List("1.1.1.1", "8.8.8.8")
}
