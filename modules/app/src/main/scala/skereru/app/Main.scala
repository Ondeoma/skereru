package skereru.app

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import com.comcast.ip4s.*
import doobie.implicits.*
import org.http4s.*
import org.http4s.ember.client.EmberClientBuilder
import org.http4s.ember.server.EmberServerBuilder
import sbirds.http.ServerTls.buildWithTls
import sbirds.http.{
  BodyLimit,
  Errors,
  Health,
  RateLimit,
  RateLimitConfig,
  SecurityHeaders,
  Spa,
  UserEventRoutes,
  UserReconciler
}
import sbirds.observe.Log
import skereru.core.ErrorCode
import skereru.api.*
import sbirds.auth.OidcClient
import skereru.auth.{OidcSettings, SecretBox}
import skereru.db.*
import skereru.mail.*
import sbirds.observe.{HttpClientTelemetry, HttpTelemetry, Metrics, RumRoutes, Telemetry}
import skereru.storage.*
import sbirds.storage.S3Config

import java.net.InetAddress
import java.nio.file.Paths
import scala.concurrent.duration.*

final case class AppConfig(
  port: Int,
  /** HTTP の待ち受けアドレス（BIND_HOST. sbirds.http.Env.bindHost）。 */
  httpBind: Host,
  /** X-Forwarded-For を信じる接続元（ロードバランサー）。 */
  trustedProxies: List[(InetAddress, Int)],
  db: DbConfig,
  oidc: Option[OidcSettings],
  api: ApiConfig,
  mail: MailConfig,
  staticDir: Option[String],
  s3: Option[S3Config],
  appSecret: String,
  /** 前の APP_SECRET（SecretBox で読むときだけ使う. 保存したメッセージの鍵〔blob_key〕も、起動のときに今の鍵で包み直す）. */
  appSecretPrevious: List[String],
  encryptAtRest: Boolean,
  tlsCert: Option[String],
  tlsKey: Option[String],
  stsMode: String,
  nodeId: String,
  /** 兄弟のカレンダー（skuaka）の URL。招待をカレンダーに足すときに使う（管理者が決める）。 */
  skuakaUrl: Option[String] = None,
  /** 兄弟のチャット（stui）との OAuth 連携。受信の通知を stui に送る。 */
  stui: Option[sbirds.links.LinkConfig] = None,
  /** 兄弟のファイル共有（skawau）との OAuth 連携。添付を skawau から付ける・skawau に保存する。 */
  skawau: Option[sbirds.links.LinkConfig] = None,
  /** 兄弟の AI のエージェント（skakapo）との OAuth 連携。要点から本文の下書きを作る。 */
  skakapo: Option[sbirds.links.LinkConfig] = None,
  /** 利用者が決めた通知先（受信 Webhook・Webhook）へ送ってよい宛先（NOTIFY_ALLOW_INTERNAL）。 */
  notifyPolicy: sbirds.net.NetGuard.Policy = sbirds.net.NetGuard.Policy.publicOnly)

object Main extends IOApp.Simple {

  // ログにトレースの ID・操作したユーザーを載せるため、IOLocal の文脈を Java のライブラリから見えるようにする
  // （IORuntime を作る前に設定する必要がある. オブジェクトの初期化は main より先に動く）
  Telemetry.prepare()

  private val version =
    Option(getClass.getPackage.getImplementationVersion).orElse(sys.env.get("APP_VERSION")).getOrElse("dev")

  private given org.typelevel.log4cats.LoggerFactory[IO] = org.typelevel.log4cats.slf4j.Slf4jFactory.create[IO]

  // メールのプロトコル（スレッドで動く処理）のログ. 標準出力と skorimako に、トレースの ID 付きで出る
  private val log: String => Unit = Log.line

  def run: IO[Unit] =
    for {
      cfg <- Config.load
      n <- Database.migrateWithRetry(cfg.db, notReady = ErrorCode.DatabaseNotReady)
      _ <- Log.println(s"[skereru] database migrated ($n migration(s) applied); node ${cfg.nodeId}")
      _ <- (for {
        _ <- Telemetry.resource("skereru", version, runtime)
        xa <- Database.transactor(cfg.db, startWithoutDb = true)
        _ <- gauges(xa, cfg)
        // 外への呼び出しもトレースに出す（traceparent を付けて送る）
        http <- EmberClientBuilder.default[IO].withTimeout(30.seconds).build.map(HttpClientTelemetry(_))
        users = new UserStore(xa)
        domains = new DomainStore(xa)
        mail = new MailStore(xa)
        queue = new QueueStore(xa)
        schedules = new ScheduleStore(xa)
        lock = new JobLock(xa, cfg.nodeId)
        box = SecretBox(cfg.appSecret, cfg.appSecretPrevious)
        crypto <- Resource.eval(BlobCrypto.load(xa, box, cfg.appSecret :: cfg.appSecretPrevious, cfg.encryptAtRest))
        cache = new BlobCache(128L * 1024 * 1024)
        blobs <- cfg.s3 match {
          case Some(c) => S3Blobs.resource(c, mail, crypto, cache).widen[Blobs]
          case None => Resource.pure[IO, Blobs](new PgBlobs(mail, crypto, cache))
        }
        blobRotation = new BlobRotation(xa, box, blobs, crypto)
        // ログインと、IdP（sruru）で使えなくなった利用者を止める仕組み（知らせの署名・1 日 1 回の照らし合わせ）で同じものを使う
        oidc <- Resource.eval(cfg.oidc.traverse(o => OidcClient.create(o.config, http)))
        idpEvents = new IdpUserEvents(users, cfg.oidc.exists(_.trustEmail))
        // アイコンの sruru との連携（sruru のアプリの設定を定期的に読む. OIDC なしなら常に無効）
        avatarSync = new sbirds.http.AvatarSync(new sbirds.auth.IdpDirectory(http, cfg.oidc.map(_.config)))
        tls <- Resource.eval(IO.blocking(new TlsHolder(
          cfg.tlsCert.map(Paths.get(_)),
          cfg.tlsKey.map(Paths.get(_)),
          cfg.mail.hostname,
          log
        )))
        topic <- Resource.eval(fs2.concurrent.Topic[IO, java.util.UUID])
        dns = new JndiDns(cfg.mail.dnsServers)
        changes = new ChangeHub(mail, topic, users.usable)
        spam = new SpamFilter(dns, queue, cfg.mail, log)
        delivery = new Delivery(
          mail,
          domains,
          users,
          queue,
          blobs,
          spam,
          new Signer(domains, box, Some(dns)),
          cfg.mail,
          log,
          changes.publish
        )
        mailAuth = new MailAuth(users)
        // MCP の OAuth（sruru が resource を指定されて出した JWT）. リソースの URL は sruru のアプリの「MCP のリソースの URL」と同じ値
        mcpResource = cfg.api.publicUrl.stripSuffix("/") + "/mcp"
        sess = new SessionAuth(users, cfg.api, oidc.map(new sbirds.auth.McpAccessTokens(_, mcpResource)))
        adminSvc = new AdminService(
          xa,
          users,
          domains,
          mail,
          delivery,
          box,
          // DNS の設定の確認は、公開のリゾルバーで、覚えずに毎回引く（「再確認」ですぐに反映されるように）
          new JndiDns(cfg.mail.dnsCheckServers, ttlSeconds = 0),
          cfg.mail,
          cfg.api
        )
        mailSvc = new MailService(mail, users, domains, queue, blobs, delivery, cfg.mail, changes.publish, schedules)
        imports = new ImportStore(xa)
        dmarc = new DmarcStore(xa)
        importer = new Importer(mail, imports, blobs, box, dns, cfg.mail, log, changes.publish)
        imapSyncs = new ImapSyncStore(xa)
        imapSyncer = new ImapSyncer(importer, imapSyncs, box, log, changes.publish)
        invites = new InviteService(mailSvc, users, domains, mail, delivery, box, http, cfg.skuakaUrl, cfg.mail)
        worker = new OutboundWorker(queue, blobs, new SmtpClient(cfg.mail, dns), delivery, cfg.mail, log)
        pushStore = new sbirds.push.PushStore(xa, Some(box))
        push <- Resource.eval(sbirds.push.PushService.create(pushStore, http, cfg.api.publicUrl, "skereru"))
        _ <- Resource.eval(delivery.refreshDomains *> startupNotes(cfg))
        // DMARC の集計レポートは、このサーバーのドメインについてのものだけを保存する
        _ = delivery.onDmarcReport = (raw, authenticated) =>
          skereru.core.DmarcReport.fromMessage(raw) match {
            case Left(e) => Log.report(ErrorCode.DmarcReportUnreadable, e.toString)
            case Right(a) => delivery.isLocalDomain(a.domain).ifM(
                dmarc.save(a, authenticated),
                IO(log(s"[dmarc] report for unknown domain ${a.domain}"))
              )
          }
        // 受信トレイに届いた新着は、この端末で受け取る設定（PWA のプッシュ通知）にしていれば、ブラウザを閉じていても知らせる
        _ = delivery.onInboxMail = (uid, id, root) => push.send(uid, newMailPush(id, root))
        // stui・Webhook への受信の通知。利用者が決めた URL へは、確かめた IP にそのままつなぐクライアントで送る
        notifyStore = new NotifyStore(xa)
        hookHttp <- sbirds.net.NetGuard.client(cfg.notifyPolicy, timeout = 30.seconds).map(HttpClientTelemetry(_))
        tokens = new sbirds.links.IntegrationTokenStore(xa)
        stuiLink = cfg.stui.map(c => new sbirds.links.LinkClient(c, http, tokens, box))
        skawauLink = cfg.skawau.map(c => new sbirds.links.LinkClient(c, http, tokens, box))
        skakapoLink = cfg.skakapo.map(c => new sbirds.links.LinkClient(c, http, tokens, box))
        stui = stuiLink.map(new sbirds.links.StuiClient(_))
        notifier = new NotifyService(notifyStore, stui, hookHttp, cfg.notifyPolicy, box, cfg.api.publicUrl)
        // skawau（ファイル共有）: 添付を skawau から付ける・skawau に保存する（規則の「添付を skawau に保存」は保存待ちに積む）
        skawau = skawauLink.map(l => new SkawauService(l, mailSvc, new SkawauSaveStore(xa), cfg.api.maxUploadBytes))
        _ = delivery.onMailStored = (uid, id, root, box, inbox, o) =>
          notifier.mailArrived(uid, id, root, box, inbox, o.notifyTargets) *>
            skawau.traverse_(_.enqueue(uid, id)).whenA(o.saveAttachments)
        _ <- MailServers.start(MailServers.Deps(cfg.mail, Some(tls), delivery, mailAuth, mail, blobs, queue, dns, log))
        loops = List[IO[Unit]](
          UserReconciler.optional(oidc, http, lock, idpEvents)(users.oidcSubs),
          // 表示の URL は読むたびに SQL で組むので、切り替えのときに書き換えるものはない
          avatarSync.poll()(),
          // 保存した連携のトークンが、連携を始めた利用者のものかを確かめる（別のアカウントで許可されたものを消す）
          sbirds.links.LinkAccountCheck.run(
            List(stuiLink, skawauLink, skakapoLink).flatten,
            tokens.subOf(_, sbirds.db.AccountSql(sub = "oidc_sub")),
            Some(lock)
          ),
          worker.loop,
          worker.expireLoop,
          // stui・Webhook への通知の送信待ち（SKIP LOCKED で分担する）
          notifier.loop,
          notifier.purgeLoop,
          // 規則の「添付を skawau に保存」の保存待ち
          skawau.fold(IO.never[Unit])(_.loop),
          skawau.fold(IO.never[Unit])(_.purgeLoop),
          // Gmail などからの IMAP の取り込み（待っているものを、どれかのノードが引き受ける）
          importer.loop(cfg.nodeId),
          // IMAP の定期的な同期（時刻が来たものを、どれかのノードが引き受ける）
          imapSyncer.loop(cfg.nodeId),
          // 予約送信（時刻が来たもの）とスヌーズ（時刻が来たもの）。行の取り合いは SKIP LOCKED で、どのノードでも動かしてよい
          Periodic.run(10.seconds, 2.seconds, ErrorCode.ScheduledSendFailed)(mailSvc.sendDue *> mailSvc.wakeSnoozed),
          Periodic.run(1.minute, 1.minute, ErrorCode.DomainRefreshFailed)(delivery.refreshDomains),
          Periodic.run(10.minutes, 10.minutes, ErrorCode.TlsReloadFailed)(IO.blocking(tls.reloadIfChanged())),
          Periodic.run(5.minutes, 1.hour, ErrorCode.PurgeFailed)(lock.exclusive("purge", 50.minutes)(
            IO.realTimeInstant.flatMap(users.purgeExpired) *> mail.purgeUploads() *> blobs.purge().void *>
              queue.purgeGreylist() *>
              queue.purgeLog(90) *> queue.purgeDone(30) *> dmarc.purge(400) *> users.purgeAudit(365) *>
              queue.purgeBayes().void
          )),
          // 保存したメールの鍵を読み直し（ほかのノードの暗号化し直しで増えた鍵）、頼まれていれば暗号化し直す（1 台だけ）
          Periodic.run(1.minute, 1.minute, ErrorCode.BlobRotationFailed)(
            crypto.refresh *> lock.exclusive("blob-rotation", 5.minutes)(blobRotation.run().void)
          ),
          Periodic.run(15.minutes, 6.hours, ErrorCode.RetentionFailed)(lock.exclusive("retention", 5.hours)(
            mail.purgeOld(skereru.shared.SpecialUse.Junk, cfg.mail.junkRetentionDays) *>
              mail.purgeOld(skereru.shared.SpecialUse.Trash, cfg.mail.trashRetentionDays).void
          )),
          // 置かれたままのメールからのベイズの学習（1 台だけ. 初めは溜まっているメールを 10 分ごとに 500 通ずつ）
          IO.whenA(cfg.mail.bayesAutoLearn)(Periodic.run(3.minutes, 10.minutes, ErrorCode.BayesLearnFailed)(
            lock.exclusive(
              "bayes-learn",
              9.minutes
            )(new BayesAutoLearn(queue, blobs, cfg.mail.thresholds.junk, log).run.void)
          ))
        )
        _ <- loops.traverse_(_.background)
        // 平文の秘密を暗号化して移し、保存した秘密を今の鍵の v2 に書き直す（JobLock で 1 台だけ）
        _ <- Secrets.run(xa, lock, box).background
        rest =
          // ロードバランサー用のヘルスチェック。DB（プライマリ）に書けない状態なら 503
          Health.routes(
            Database.isPrimary(xa),
            s"ok ${cfg.nodeId}",
            e => Log.report(ErrorCode.HealthCheckFailed, "", e)
          ) <+>
            new AuthRoutes(oidc, users, adminSvc, sess, cfg.api, cfg.mail, cfg.oidc.exists(_.trustEmail)).routes <+>
            new OAuthRoutes(new OAuthStore(xa), users, sess, cfg.api).routes <+>
            new MeRoutes(users, domains, mail, queue, sess, cfg.mail, notifyStore).routes <+>
            new AvatarRoutes(new AvatarStore(xa), avatarSync, sess).routes <+>
            new MailRoutes(mailSvc, mail, schedules, sess, cfg.api, changes).routes <+>
            new ImportRoutes(importer, imports, mail, blobs, sess).routes <+>
            new ImapSyncRoutes(imapSyncer, imapSyncs, sess).routes <+>
            new InviteRoutes(invites, sess).routes <+>
            new AdminRoutes(adminSvc, users, domains, mail, queue, delivery, dmarc, sess).routes <+>
            new BlobKeyRoutes(blobRotation, cfg.encryptAtRest, users, sess).routes <+>
            new WellKnownRoutes(domains, cfg.mail, cfg.stsMode).routes <+>
            RumRoutes.routes <+>
            new PushRoutes(pushStore, push, sess).routes <+>
            new NotifyRoutes(notifier, stui, sess).routes <+>
            new SkawauRoutes(skawau, sess).routes <+>
            new SkakapoRoutes(skakapoLink.map(new DraftAssistService(_, mailSvc)), sess).routes <+>
            new LinkRoutes(
              (stuiLink.map("stui" -> _) ++ skawauLink.map("skawau" -> _) ++ skakapoLink.map("skakapo" -> _)).toMap,
              cfg.api.publicUrl,
              sess,
              (p, uid) => if p == "skawau" then skawau.flatTraverse(_.lastFailure(uid)) else IO.pure(None)
            ).routes
        uploadKeys = sbirds.mcp.McpUploads.Keys.of(box.encrypt, box.decrypt)
        mcpOAuth = cfg.oidc.map(o =>
          sbirds.mcp.McpServer.OAuthResource(mcpResource, o.config.issuer, List("skereru:read", "skereru:write"))
        )
        app = UserEventRoutes.optional(oidc, idpEvents) <+> rest <+>
          new McpRoutes(
            rest,
            sess,
            cfg.api.publicUrl,
            cfg.api.version,
            uploadKeys,
            cfg.api.maxUploadBytes,
            mcpOAuth
          ).routes
        // ビルド済みの画面の配信。存在しないパスは index.html（SPA）
        pages = cfg.staticDir.fold(app)(d =>
          app <+> Spa.routes(
            d,
            Spa.startsWith("api", "auth", "mcp", "oauth", ".well-known"),
            notFound = Errors.respond(ErrorCode.PageNotFound),
            appNames = sess.appNames
          )
        )
        // 本文の大きさの上限（添付ファイルの上限 + 1MB）。巨大な本文でメモリを使い切らせない
        all = BodyLimit(cfg.api.maxUploadBytes + 1024 * 1024)(rateLimited(pages, rateLimit(cfg)))
        httpApp <- HttpTelemetry(
          SecurityHeaders.app(HeaderPolicy(cfg.api))(
            ReqInfo.middleware(cfg.trustedProxies)(Errors.handle(all.orNotFound, ErrorCode.Unexpected))
          ),
          List("/api", "/auth", "/mcp", "/.well-known")
        )
        _ <- EmberServerBuilder.default[IO]
          .withHost(cfg.httpBind)
          .withPort(Port.fromInt(cfg.port).getOrElse(port"8080"))
          .withShutdownTimeout(5.seconds)
          .withMaxHeaderSize(32 * 1024)
          .withHttpApp(httpApp)
          .buildWithTls
        _ <- Resource.eval(Log.println(
          s"[skereru] listening on :${cfg.port} (${cfg.api.publicUrl}), mail host ${cfg.mail.hostname}"
        ))
      } yield ()).useForever
    } yield ()

  /**
   * 回数の制限の設定。RATE_LIMIT_AUTH（既定は lib と同じ 20）・RATE_LIMIT_PUBLIC を環境変数から読む（0 なら制限しない）。
   * 信じるプロキシは、ReqInfo と同じ cfg.trustedProxies（TRUSTED_PROXIES。未設定ならループバックだけ）を使う
   * （RateLimitConfig.fromEnv は未設定なら「どのプロキシも信じない」になり、既定が変わってしまうので使わない）。
   */
  private def rateLimit(cfg: AppConfig): RateLimitConfig = {
    val default = RateLimitConfig()
    RateLimitConfig(
      sbirds.http.Env.int("RATE_LIMIT_AUTH").getOrElse(default.authPerMinute),
      sbirds.http.Env.int("RATE_LIMIT_PUBLIC").getOrElse(default.publicPerMinute),
      cfg.trustedProxies.flatMap((net, bits) => IpAddress.fromBytes(net.getAddress).map(Cidr(_, bits)))
    )
  }

  /**
   * IP ごとの回数の制限（1分あたり・ノードごと。0 なら制限しない）。数え方は全サービス共通（sbirds.http.RateLimit.standard）:
   * ログイン（/auth/…）と OAuth の認可の画面（/oauth/authorize）を RATE_LIMIT_AUTH（既定 20）、
   * OAuth のトークンの発行・失効（/oauth/token・/oauth/revoke）と公開の API（/api/public/…）を RATE_LIMIT_PUBLIC（既定 120）で数える。
   */
  private def rateLimited(routes: HttpRoutes[IO], cfg: RateLimitConfig): HttpRoutes[IO] =
    RateLimit.standard(routes, cfg, ErrorCode.TooManyRequests)()

  /** DB から定期的に読むメトリクス（skorimako のダッシュボード・アラート用）。 */
  private def gauges(xa: doobie.Transactor[IO], cfg: AppConfig): Resource[IO, Unit] = {
    def q(sqlText: doobie.Fragment): IO[Long] = sqlText.query[Long].unique.transact(xa)
    val quota = cfg.mail.defaultQuotaBytes
    List(
      Metrics.gauge(
        "skereru.users.total",
        "有効なユーザーの数"
      )(q(sql"select count(*) from app_user where not disabled and idp_revoked_at is null")),
      Metrics.gauge(
        "skereru.users.active_24h",
        "24時間以内に画面にログインしたユーザーの数"
      )(q(sql"select count(*) from app_user where last_login_at > now() - interval '24 hours'")),
      Metrics.gauge(
        "skereru.sessions.active",
        "有効なセッションの数"
      )(q(sql"select count(*) from session where expires_at > now()")),
      Metrics.gauge("skereru.domains.total", "有効なドメインの数")(q(sql"select count(*) from domain where enabled")),
      Metrics.gauge(
        "skereru.queue.outbound",
        "外への送信待ちの数（配送のキューの長さ）"
      )(q(sql"select count(*) from outbound where status = 'queued'")),
      Metrics.gauge(
        "skereru.queue.outbound_retrying",
        "送信待ちのうち、再送中のものの数"
      )(q(sql"select count(*) from outbound where status = 'queued' and attempts > 0")),
      Metrics.gauge(
        "skereru.scheduled.pending",
        "予約送信の待ちの数"
      )(q(sql"select count(*) from scheduled_send where status = 'queued'")),
      Metrics.gauge(
        "skereru.imports.active",
        "実行中・待ちの取り込みの数"
      )(q(sql"select count(*) from import_job where status in ('queued', 'running')")),
      Metrics.gauge(
        "skereru.mailbox.used_bytes",
        "メールボックスの使用量の合計（バイト）"
      )(q(sql"select coalesce(sum(used_bytes), 0)::bigint from app_user")),
      Metrics.gauge("skereru.mailbox.near_quota", "容量の90%以上を使っているユーザーの数")(
        q(sql"select count(*) from app_user where not disabled and used_bytes >= 0.9 * coalesce(quota_bytes, $quota)")
      ),
      Metrics.gauge(
        "skereru.mail.received_24h",
        "24時間以内に外から受け取ったメールの数"
      )(q(sql"select count(*) from mail_log where direction = 'in' and at > now() - interval '24 hours'"))
    ).sequence_
  }

  /** 新着のプッシュ通知の中身（差出人・件名. 開くとそのメール）。画面の新着の通知（Notify）と同じ tag にして、重ねて出さない。 */
  private def newMailPush(id: java.util.UUID, root: skereru.core.MimePart): sbirds.push.PushMessage = {
    val from = root.header("From").flatMap(skereru.core.Address.parseOne).map(a =>
      a.nameDecoded.getOrElse(a.address)
    ).getOrElse("新しいメール")
    val subject =
      root.header("Subject").map(skereru.core.Mime.decodeHeader).map(_.trim).filter(_.nonEmpty).getOrElse("(件名なし)")
    sbirds.push.PushMessage(from, subject, s"/m/$id", Some("skereru-new"))
  }

  private def startupNotes(cfg: AppConfig): IO[Unit] =
    IO.whenA(
      cfg.oidc.isEmpty
    )(Log.println("[skereru] WARNING: OIDC が未設定です。開発用のログイン（DEV_LOGIN）を使います。本番では使わないでください")) *>
      IO.whenA(
        cfg.mail.allowPlainAuth
      )(Log.println("[skereru] WARNING: ALLOW_PLAIN_AUTH=true のため、暗号化されていない接続でもパスワードを受け付けます（開発用）")) *>
      IO.whenA(
        !cfg.encryptAtRest
      )(Log.println("[skereru] WARNING: ENCRYPT_AT_REST=false のため、メッセージを暗号化せずに保存します")) *>
      IO.whenA(
        cfg.mail.relay.isEmpty
      )(Log.println("[skereru] 外への送信は MX へ直接行います（ポート25の外向きの通信が必要です。使えない環境では RELAY_HOST を設定してください）"))
}
