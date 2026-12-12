package skereru.mail

import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import skereru.core.*
import skereru.db.*
import skereru.shared.*

import java.net.InetAddress
import java.time.Instant
import java.util.UUID

/** 受信したメッセージの迷惑メール判定（送信ドメイン認証・DNSBL・ベイズ・ウイルス・規則）。 */
final class SpamFilter(dns: JndiDns, queue: QueueStore, cfg: MailConfig, log: String => Unit) {
  private val spf = new Spf(dns)
  private val dkim = new Dkim(dns)
  private val dmarc = new Dmarc(dns)
  private val clam = cfg.clamav.map(sbirds.storage.ClamdScanner(_))

  /** 差出人のドメインの SPF が pass か（グレイリストの鍵に使う）。 */
  def spfPasses(ip: InetAddress, mailFrom: String, helo: String): IO[Boolean] =
    IO.blocking(spf.check(ip, mailFrom, helo) == SpfResult.Pass)

  /** fromAuthenticated: From のドメインが SPF か DKIM で認証されたか（許可する差出人を効かせる条件）。 */
  final case class Result(verdict: SpamVerdict,
                          auth: AuthResultDto,
                          header: String,
                          json: Json,
                          fromAuthenticated: Boolean)

  def check(raw: Array[Byte],
            root: MimePart,
            ip: InetAddress,
            helo: String,
            mailFrom: String,
            bayesUser: Option[UUID],
            isLocalDomain: String => Boolean,
            protectedDomains: Set[String] = Set.empty): IO[Result] = {
    val fromDomain = root.header("From").flatMap(Address.parseOne).map(_.domain).getOrElse("")
    val mfDomain = if mailFrom.isEmpty then helo else Address.domainOf(mailFrom)
    // 互いに関係しない問い合わせは並列にする（DMARC だけは SPF・DKIM の結果を使う）
    val authIO =
      (IO.blocking(spf.check(ip, mailFrom, helo)), IO.blocking(dkim.verify(raw, Instant.now()))).parTupled.flatMap {
        (spfRes, dkimRes) =>
          IO.blocking(if fromDomain.isEmpty then DmarcResult("none", "none", "")
          else dmarc.evaluate(fromDomain, spfRes, mfDomain, dkimRes))
            .map(d => (spfRes, dkimRes, d))
      }
    val rdnsIO = IO.blocking(dns.verifiedReverse(ip))
    val blIO = IO.blocking(if ip.isLoopbackAddress || ip.isSiteLocalAddress then Nil else dns.dnsbl(ip, cfg.dnsblZones))
    val virusIO: IO[Option[String]] = clam.fold(IO.pure(None))(c =>
      c.scan(raw).map {
        case sbirds.storage.ScanResult.Infected(name) => Some(name)
        case sbirds.storage.ScanResult.Skipped(reason) => log(s"[spam] clamd: 調べませんでした（$reason）"); None
        case sbirds.storage.ScanResult.Clean => None
      }.handleError(e => { log(s"[spam] clamd: $e"); None })
    )
    val uriblIO =
      if cfg.uriblZones.isEmpty then IO.pure(Nil)
      else
        SpamRules.uriblCandidates(raw, root).filterNot(isLocalDomain).parTraverse(d =>
          IO.blocking(dns.uribl(d, cfg.uriblZones))
        ).map(_.flatten)
    (authIO, rdnsIO, blIO, virusIO, uriblIO).parTupled.flatMap {
      case ((spfRes, dkimRes, dmarcRes), rdns, bl, virus, uribl) => {
        val toks = Bayes.tokens(raw, root)
        bayesUser.traverse(u => queue.bayesCounts(u, toks)).map(_.flatMap((c, s, h) =>
          skereru.core.Bayes.classify(c, s, h)
        )).map { bayes =>
          {
            val in = SpamInput(
              raw,
              root,
              Some(ip),
              helo,
              rdns,
              mailFrom,
              spfRes,
              dkimRes,
              dmarcRes,
              bl,
              bayes,
              // From のどれか1つでもこのサーバーのドメインなら、名乗っているとみなす
              claimsLocalDomain =
                SpamRules.fromAddresses(root).exists(a => a.domain.nonEmpty && isLocalDomain(a.domain)),
              virus = virus,
              now = Instant.now(),
              uriblHits = uribl,
              protectedDomains = protectedDomains ++ cfg.protectedDomains
            )
            val v = SpamRules.evaluate(in, cfg.thresholds)
            val dkimStr = dkimRes.find(_.pass).map(r => s"pass (d=${r.domain})").orElse(dkimRes.headOption.map(r =>
              s"${r.result} (d=${r.domain})"
            )).getOrElse("none")
            val auth = AuthResultDto(
              s"${spfRes.label} (${if mailFrom.isEmpty then "helo=" + helo else "smtp.mailfrom=" + mailFrom})",
              dkimStr,
              s"${dmarcRes.result} (p=${dmarcRes.policy} header.from=$fromDomain)"
            )
            val header = SpamFilter.authHeader(cfg.hostname, spfRes, mailFrom, dkimRes, dmarcRes, fromDomain)
            Result(
              v,
              auth,
              header,
              auth.asJson,
              dmarcRes.pass || Dmarc.fromAuthenticated(fromDomain, spfRes, mfDomain, dkimRes)
            )
          }
        }
      }
    }
  }
}

object SpamFilter {

  /** ヘッダーに入れてよい名前（ドメイン・セレクター）。外れるものは入れない（別の結果を足したように見せられないよう）。 */
  private val Token = "[A-Za-z0-9._-]+".r
  private def safe(s: String): Option[String] = Option(s).filter(Token.matches)

  /** Authentication-Results（RFC 8601）。メールから取った値は、文字を確かめてから入れる。 */
  def authHeader(hostname: String,
                 spf: SpfResult,
                 mailFrom: String,
                 dkim: List[DkimResult],
                 dmarc: DmarcResult,
                 fromDomain: String): String = {
    val mf =
      if mailFrom.isEmpty then Some("<>")
      else Some(mailFrom).filter(_.forall(c => c > ' ' && c < 0x7f && !";()\\\"".contains(c)))
    val dkimPart =
      if dkim.isEmpty then "dkim=none"
      else
        dkim.map(r =>
          s"dkim=${r.result}" + safe(r.domain).fold("")(d => s" header.d=$d") + safe(r.selector).fold("")(x =>
            s" header.s=$x"
          )
        ).mkString(";\r\n\t")
    s"Authentication-Results: $hostname;\r\n\tspf=${spf.label}" + mf.fold("")(m => s" smtp.mailfrom=$m") +
      s";\r\n\t$dkimPart;\r\n\tdmarc=${dmarc.result} (p=${dmarc.policy})" +
      safe(fromDomain).fold("")(d => s" header.from=$d") + "\r\n"
  }
}
