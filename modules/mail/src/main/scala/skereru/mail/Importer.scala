package skereru.mail

import sbirds.db.*
import sbirds.net.NetGuard
import sbirds.observe.Log

import skereru.core.ErrorCode

import cats.effect.*
import cats.effect.std.Dispatcher
import cats.syntax.all.*
import io.circe.parser.decode
import io.circe.syntax.*
import skereru.auth.SecretBox
import skereru.core.*
import skereru.db.*
import skereru.shared.*

import java.io.ByteArrayOutputStream
import java.net.InetAddress
import java.time.Instant
import java.util.{Properties, UUID}
import scala.concurrent.duration.*

/** 1通の取り込みの結果。 */
enum ImportOutcome {
  case Imported, Duplicate, TooLarge, OverQuota, Failed
}

/** IMAP の取り込みの接続先（暗号化して import_job に置く）。 */
final case class ImapSource(host: String, port: Int, user: String, password: String) derives io.circe.Encoder.AsObject,
    io.circe.Decoder

/**
 * ほかのサービス（Gmail など）からのメールの取り込み。
 * 同じ本体（内容の HMAC が同じ）のメッセージがすでにあれば取り込まないので、途中で止まっても最初からやり直せばよい。
 */
final class Importer(mail: MailStore,
                     store: ImportStore,
                     blobs: skereru.storage.Blobs,
                     box: SecretBox,
                     dns: JndiDns,
                     cfg: MailConfig,
                     log: String => Unit,
                     notify: UUID => IO[Unit],
                     netPolicy: Option[NetGuard.Policy] = None) {

  // 取り込み元の IMAP につないでよいアドレス（試験では同じ機械のサーバーを相手にするため、差し替えられるようにする）
  private val policy = netPolicy.getOrElse(cfg.outboundPolicy)

  // ---------------------------------------------------------------- 1通の取り込み（IMAP・ファイルで共通）

  /** 取り込み先のメールボックス（フォルダはなければ作る）。1回の取り込みの間、名前ごとに覚えておく。 */
  final class Boxes(userId: UUID) {
    private val cache = scala.collection.mutable.Map.empty[ImportTarget, UUID]
    def apply(t: ImportTarget): IO[UUID] = cache.get(t) match {
      case Some(id) => IO.pure(id)
      case None =>
        val found: IO[Mailbox] = t match {
          case ImportTarget.Special(u) =>
            mail.special(
              userId,
              u
            ).flatMap(_.fold(mail.ensureDefaults(userId) *> mail.special(userId, u).map(_.get))(IO.pure))
          case ImportTarget.Folder(n) =>
            mail.mailboxByName(userId, n).flatMap {
              case Some(b) => IO.pure(b)
              case None => mail.createMailbox(userId, n).flatMap {
                  case Right(b) => IO.pure(b)
                  // 同時に作られた・上限を超えたなどは、「取り込み」にまとめる
                  case Left(_) if n != MailImport.Fallback =>
                    this(ImportTarget.Folder(MailImport.Fallback)).flatMap(id => mail.mailbox(id).map(_.get))
                  case Left(e) => IO.raiseError(new IllegalStateException(e.message))
                }
            }
        }
        found.map { b => cache(t) = b.id; b.id }
    }
  }

  /** 1通を取り込む。targets のそれぞれに入れる（本体は1つだけ保存される）。 */
  def importOne(userId: UUID,
                raw: Array[Byte],
                boxes: Boxes,
                p: Placement,
                date: Option[Instant],
                onlyIfNew: Boolean = false): IO[ImportOutcome] =
    if raw.length > cfg.maxMessageBytes then IO.pure(ImportOutcome.TooLarge)
    else if p.targets.isEmpty then IO.pure(ImportOutcome.Duplicate)
    else
      mail.quota(userId, cfg.defaultQuotaBytes).flatMap {
        (quota, used) =>
          if used + raw.length > quota then IO.pure(ImportOutcome.OverQuota)
          else
            blobs.put(raw).flatMap { blobId =>
              // onlyIfNew: Gmail の「すべてのメール」は、ほかのフォルダで取り込んだものを除く（ユーザーのどこにもないものだけ）
              (if onlyIfNew then store.exists(userId, None, blobId) else IO.pure(false)).flatMap {
                case true => IO.pure(ImportOutcome.Duplicate)
                case false =>
                  val root = Mime.parse(raw)
                  val internal = date.orElse(root.header("Date").flatMap(Dates.parseRfc5322)).getOrElse(Instant.now())
                  val flags = (if p.seen then List(Flag.Seen) else Nil) ++
                    (if p.flagged then List(Flag.Flagged) else Nil)
                  p.targets.traverse { t =>
                    boxes(t).flatMap { boxId =>
                      store.exists(userId, Some(boxId), blobId).flatMap {
                        case true => IO.pure(false)
                        case false => mail.insert(
                            userId,
                            boxId,
                            Indexer.index(raw, blobId, internal, flags, None, None, Some(root))
                          ).as(true)
                      }
                    }
                  }.map(r => if r.contains(true) then ImportOutcome.Imported else ImportOutcome.Duplicate)
              }
            }
      }

  /** ファイル（mbox・.eml）の1通の置き場所。Google Takeout の mbox は X-Gmail-Labels のとおりに、それ以外は folder に入れる。 */
  def filePlacement(raw: Array[Byte], folder: String): Placement = {
    // ヘッダーだけを読む
    val headers = Mime.parseHeaders(Mime.latin1(raw, 0, Mime.headerEnd(raw, 0, raw.length)))
    headers.find(_.name.equalsIgnoreCase("X-Gmail-Labels")).map(_.raw) match {
      case Some(l) => MailImport.gmailPlacement(MailImport.gmailLabels(l.replaceAll("\r?\n[ \t]", " ")))
      case None =>
        Placement(List(ImportTarget.Folder(MailImport.folderName(folder, '/'))), seen = true, flagged = false)
    }
  }

  /**
   * ファイルの取り込みで、画面が送った何通か（[4バイトの長さ][本体]の並び）を取り込む。
   * tooLarge: 画面が大きすぎて送らなかった数（失敗に数える）。改行は CRLF にそろえる（IMAP で取り込んだものと同じ本体になる）。
   */
  def importBatch(userId: UUID,
                  jobId: UUID,
                  framed: Array[Byte],
                  folder: String,
                  tooLarge: Int = 0): IO[Either[String, ImportBatchDto]] =
    store.find(userId, jobId).flatMap {
      case None => IO.pure(Left("取り込みが見つかりません"))
      case Some(j) if j.kind != "file" || j.status != "running" => IO.pure(Left("この取り込みは終わっています"))
      case Some(_) =>
        Importer.unframe(framed) match {
          case None => IO.pure(Left("送られたデータの形が正しくありません"))
          case Some(msgs) =>
            val boxes = new Boxes(userId)
            // ラベルのヘッダーは置き場所に使ったら外す（書き出したものを戻したときや、IMAP で取り込んだものと同じ本体になり、重複として扱える）
            def strip(raw: Array[Byte]) = RawHeaders.filter(raw)(h =>
              !h.name.equalsIgnoreCase("X-Gmail-Labels") && !h.name.equalsIgnoreCase("X-GM-THRID")
            )
            msgs.map(Compose.crlf).traverse(raw =>
              importOne(userId, strip(raw), boxes, filePlacement(raw, folder), None).handleErrorWith(e =>
                Log.report(ErrorCode.ImportMessageFailed, s"$jobId: $e", e).as(ImportOutcome.Failed)
              )
            ).flatMap { rs =>
              val dto = ImportBatchDto(
                rs.count(_ == ImportOutcome.Imported),
                rs.count(_ == ImportOutcome.Duplicate),
                rs.count(o => o != ImportOutcome.Imported && o != ImportOutcome.Duplicate) +
                  math.max(0, math.min(tooLarge, 10_000))
              )
              store.progress(jobId, dto.imported, dto.skipped, dto.failed) *>
                notify(userId).whenA(dto.imported > 0).as(Right(dto))
            }
        }
    }

  // ---------------------------------------------------------------- 取り込み済みのフォルダの整理

  /**
   * 日本語の Gmail のラベルが1つにつながった名前のフォルダ（「アーカイブ済み,重要,開封済み」など。ラベルを分けずに取り込んだもの）を整理する。
   * 名前をラベルに分け直して、取り込みと同じ置き場所（ラベルのフォルダ・受信トレイ・アーカイブなど）にメールを移し、
   * 未読・スターの印を付け直して、空になったフォルダを消す。整理したフォルダの数と、移したメールの数を返す。
   */
  def tidyGmailFolders(userId: UUID): IO[TidyGmailDto] =
    mail.mailboxes(userId).flatMap { all =>
      val broken = all.filter(b =>
        b.specialUse.isEmpty && b.name.contains(',') && {
          val ls = MailImport.gmailLabels(b.name)
          ls.size > 1 && ls.exists(MailImport.isGmailSystemLabel)
        }
      ).sortBy(b => -b.name.count(_ == '/')) // 子のフォルダから（親を消せるように）
      val boxes = new Boxes(userId)
      broken.traverse { b =>
        val p = MailImport.gmailPlacement(MailImport.gmailLabels(b.name))
        for {
          uids <- mail.uidFlags(b.id).map(_.map(_.uid).toList)
          metas <- mail.byUids(b.id, uids)
          moved <-
            if metas.isEmpty then IO.pure(0)
            else
              for {
                _ <- mail.setFlags(
                  userId,
                  metas.map(_.id),
                  if p.flagged then List("\\Flagged") else Nil,
                  if p.seen then Nil else List("\\Seen")
                )
                // チャットなど置き場所のないものは、消さずにアーカイブへ
                targets <- (if p.targets.isEmpty then List(ImportTarget.Special(SpecialUse.Archive)) else p.targets)
                  .traverse(boxes(_))
                // 移す先にすでに同じメールがあれば、複製しない
                _ <- targets.traverse_(t =>
                  metas.filterA(m => store.exists(userId, Some(t), m.blobId).map(!_)).flatMap(ms =>
                    ms.map(_.uid).grouped(500).toList.traverse_(g => mail.copy(b.id, g, t, move = false))
                  )
                )
                n <- mail.deleteMessages(userId, metas.map(_.id))
              } yield n
          // 子のフォルダ（整理の対象でないもの）が残っていれば、消せないのでそのまま
          removed <- mail.deleteMailbox(userId, b.name).map(_.isRight)
        } yield (if removed then 1 else 0, moved)
      }.flatMap { rs =>
        val dto = TidyGmailDto(rs.map(_._1).sum, rs.map(_._2).sum)
        notify(userId).whenA(dto.messages > 0).as(dto)
      }
    }

  // ---------------------------------------------------------------- IMAP

  /** IMAP の取り込みを始める（ログインできるか先に確かめる。接続情報は暗号化して置き、終わったら消す）。 */
  def startImap(userId: UUID, src: ImapSource): IO[Either[String, ImportJobDto]] =
    checkLogin(src).flatMap(_.flatTraverse { s =>
      // 取り込みの ID を先に決める（接続情報の暗号化の文脈に使う）
      val id = UUID.randomUUID()
      store.create(
        userId,
        "imap",
        Importer.sourceLabel(s),
        Some(box.encrypt(s.asJson.noSpaces, skereru.auth.SecretContext.importJob(id))),
        "queued",
        id
      ).map(_.left.map(_.message))
    })

  /** 接続先を確かめて整え（ホストは小文字・ユーザー名は前後の空白を除く）、ログインできるかを試す. */
  def checkLogin(src: ImapSource): IO[Either[String, ImapSource]] = {
    val host = src.host.trim.toLowerCase
    if host.isEmpty || src.user.trim.isEmpty || src.password.isEmpty then IO.pure(Left("サーバー・ユーザー名・パスワードを入力してください"))
    else if !(Address.validDomain(host) || host.headOption.exists(_.isDigit)) || host.length > 253 then
      IO.pure(Left("サーバーの名前が正しくありません"))
    else if src.port < 1 || src.port > 65535 then IO.pure(Left("ポートが正しくありません"))
    else {
      val s = src.copy(host = host, user = src.user.trim)
      IO.blocking(withStore(s)(_ => ())).attempt.map {
        case Left(e) => Left(s"ログインできませんでした: ${Importer.reason(e)}")
        case Right(_) => Right(s)
      }
    }
  }

  /** 待っている IMAP の取り込みを1つ引き受けて、最後まで進める（定期処理から呼ぶ）。 */
  def runNext(node: String): IO[Unit] =
    store.claimImap(node).flatMap(_.traverse_ { job =>
      (IO(box.decrypt(
        job.secret,
        skereru.auth.SecretContext.importJob(job.id)
      ).toRight(new IllegalStateException("接続情報を読めません")).flatMap(decode[ImapSource](_)).fold(
        throw _,
        identity
      )).flatMap(src => runImap(job, src)) *>
        store.finish(job.id, "done", None)).handleErrorWith { e =>
        Log.report(ErrorCode.ImportJobFailed, s"${job.id}: $e", e) *>
          store.finish(job.id, "failed", Some(Importer.reason(e)))
      } *> notify(job.userId)
    })

  /**
   * IMAP のすべてのフォルダを取り込む. Gmail などは、長くつないでいると「BYE System Error」などで接続を切ることがあるので、
   * 切れたら少し待ってつなぎ直し、フォルダごとに覚えておいた UID の続きから取り込む. 進まないまま何度も切れたら失敗にする.
   */
  private def runImap(job: ImapJob, src: ImapSource): IO[Unit] = Dispatcher.sequential[IO].use(d =>
    IO.blocking {
      val b = new Bridge(d)
      def run[A](io: IO[A]): A = b.run(io)
      def cancelled = run(store.status(job.id)).contains("cancelled")
      val resume = new Importer.Resume
      Importer.retrying(
        () => resume.processed,
        () => cancelled,
        Importer.backoff,
        (n, e, wait) => {
          log(s"取り込み ${job.id}: 接続が切れました（${Importer.reason(e)}）. ${wait.toSeconds} 秒後につなぎ直します（$n 回目）")
          // 待っている間も、ほかのノードに引き取られないよう生きていることを知らせる
          var left = wait
          while left > Duration.Zero && !cancelled do {
            run(store.progress(job.id, 0, 0, 0))
            val step = left.min(30.seconds)
            Thread.sleep(step.toMillis)
            left -= step
          }
        }
      )(withStore(src)(st => importFolders(job, st, resume, b, () => cancelled)))
    }
  )

  /** つながっている IMAP のフォルダを順に取り込む（resume に、終えたフォルダと次の UID を覚える）. */
  private def importFolders(job: ImapJob,
                            st: jakarta.mail.Store,
                            resume: Importer.Resume,
                            b: Bridge,
                            cancelled: () => Boolean): Unit = {
    import jakarta.mail.*
    def run[A](io: IO[A]): A = b.run(io)
    val boxes = new Boxes(job.userId)
    eachFolder(st, cancelled, name => !resume.done(name)) { (f, t, onlyIfNew) =>
      val name = f.getFullName
      val uf = f.asInstanceOf[UIDFolder]
      run(store.progress(job.id, 0, 0, 0, Some(name)))
      // 前に切れたところ（覚えておいた UID）の続きから. 「n:*」は n より大きい UID がなくても最後の1通を返すので除く
      val from = resume.nextUid(name)
      val msgs = uf.getMessagesByUID(from, UIDFolder.MAXUID).filter(m => uf.getUID(m) >= from)
      importMessages(job.userId, f, msgs, t, onlyIfNew, boxes, b, cancelled)(
        (m, _) => resume.advance(name, uf.getUID(m)),
        (ok, dup, bad) => run(store.progress(job.id, ok, dup, bad) *> notify(job.userId).whenA(ok > 0))
      )
      if !cancelled() then resume.finish(name)
    }
  }

  /**
   * 取り込むフォルダを順に開いて f（フォルダ, 取り込み先, onlyIfNew）を呼ぶ（読むだけで開き、終えたら閉じる）.
   * 取り込まないフォルダ（ゴミ箱など）は飛ばす. 「すべてのメール」は最後に（ほかのフォルダで取り込んでいないもの＝アーカイブだけを取り込む）.
   * want: フォルダの名前で、開くかを決める（続きから取り込むとき、終えたフォルダを飛ばす）.
   */
  private[mail] def eachFolder(st: jakarta.mail.Store, cancelled: () => Boolean, want: String => Boolean = _ => true)(
    f: (jakarta.mail.Folder, ImportTarget, Boolean) => Unit): Unit = {
    import jakarta.mail.*
    val plans = st.getDefaultFolder.list("*").toList.map { f =>
      val attrs = f match {
        case i: org.eclipse.angus.mail.imap.IMAPFolder => i.getAttributes.toSet
        case _ => Set.empty[String]
      }
      f -> MailImport.imapFolder(f.getFullName, f.getSeparator, attrs)
    }
    val ordered = plans.filter(_._2 != ImapFolderPlan.AllMail) ++ plans.filter(_._2 == ImapFolderPlan.AllMail)
    ordered.foreach { (folder, plan) =>
      val target = plan match {
        case ImapFolderPlan.Into(t) => Some((t, false))
        case ImapFolderPlan.AllMail => Some((ImportTarget.Special(SpecialUse.Archive), true))
        case ImapFolderPlan.Skip => None
      }
      target.filter(_ => want(folder.getFullName)).foreach { (t, onlyIfNew) =>
        if (folder.getType & Folder.HOLDS_MESSAGES) != 0 && !cancelled() then {
          folder.open(Folder.READ_ONLY)
          try f(folder, t, onlyIfNew)
          finally scala.util.Try(folder.close(false))
        }
      }
    }
  }

  /**
   * 開いたフォルダのメッセージ msgs を 50 通ずつ取り込む. onEach: 1通を終えるたび（取り込み・重複・失敗のどれでも. 結果つき）.
   * onBatch: 50 通ごとの件数（取り込み, 重複, 失敗）.
   */
  private[mail] def importMessages(userId: UUID,
                                   f: jakarta.mail.Folder,
                                   msgs: Array[jakarta.mail.Message],
                                   t: ImportTarget,
                                   onlyIfNew: Boolean,
                                   boxes: Boxes,
                                   b: Bridge,
                                   cancelled: () => Boolean)(onEach: (jakarta.mail.Message, ImportOutcome) => Unit,
                                                             onBatch: (Int, Int, Int) => Unit): Unit = {
    import jakarta.mail.*
    def run[A](io: IO[A]): A = b.run(io)
    msgs.grouped(50).foreach { batch =>
      if !cancelled() then {
        val fp = new FetchProfile()
        fp.add(FetchProfile.Item.FLAGS); fp.add(FetchProfile.Item.SIZE);
        fp.add(UIDFolder.FetchProfileItem.UID)
        f.fetch(batch, fp)
        var (ok, dup, bad) = (0, 0, 0)
        try {
          batch.foreach { m =>
            val outcome =
              if m.getSize > cfg.maxMessageBytes then ImportOutcome.TooLarge
              else {
                val out = new ByteArrayOutputStream(math.max(1024, m.getSize))
                m.writeTo(out)
                val p = Placement(List(t), m.isSet(Flags.Flag.SEEN), m.isSet(Flags.Flag.FLAGGED))
                run(importOne(userId, out.toByteArray, boxes, p, Option(m.getReceivedDate).map(_.toInstant), onlyIfNew))
              }
            outcome match {
              case ImportOutcome.Imported => ok += 1
              case ImportOutcome.Duplicate => dup += 1
              case _ => bad += 1
            }
            onEach(m, outcome)
          }
        } finally onBatch(ok, dup, bad)
      }
    }
  }

  /** host の IP のうち、つないでよいもの（OUTBOUND_ALLOW_PRIVATE なら社内のネットワークも可）。許されないアドレスが1つでも混ざっていれば Left。 */
  private def resolve(host: String): Either[String, InetAddress] = {
    val ips = scala.util.Try(InetAddress.getByName(host)).toOption.filter(_ =>
      host.headOption.exists(c => c.isDigit || c == '[')
    ).toList match {
      case Nil => dns.addresses(host).toOption.getOrElse(Nil)
      case l => l
    }
    NetGuard.pick(host, ips, policy).left.map {
      case _: NetGuard.Rejected.Unresolvable => s"$host の IP アドレスが見つかりません"
      case _ => s"$host は内部のアドレスを指しているため、つなげません"
    }
  }

  /**
   * IMAP につないで f を呼ぶ。接続先は確かめた IP に固定する（名前を引き直させない＝DNS リバインディングの対策）。
   * opened には作ったソケットを渡す（時間を超えたときに、外から切るため）。
   */
  private[mail] def withStore[A](src: ImapSource, opened: java.net.Socket => Unit = _ => ())(
    f: jakarta.mail.Store => A): A = {
    val ip = resolve(src.host).fold(e => throw new IllegalArgumentException(e), identity)
    // 143 は STARTTLS（必須）、それ以外は最初から TLS（993 など）
    val proto = if src.port == 143 then "imap" else "imaps"
    val props = new Properties()
    props.put(s"mail.$proto.socketFactory", NetGuard.socketFactory(ip, opened = opened))
    props.put(s"mail.$proto.socketFactory.fallback", "false")
    props.put(s"mail.$proto.connectiontimeout", "15000")
    props.put(s"mail.$proto.timeout", "60000")
    props.put(s"mail.$proto.writetimeout", "60000")
    props.put(s"mail.$proto.peek", "true") // 取り込み元のメールを既読にしない
    props.put(s"mail.$proto.partialfetch", "false")
    props.put(s"mail.$proto.starttls.enable", "true")
    props.put(s"mail.$proto.starttls.required", "true") // 暗号化しない接続ではパスワードを送らない
    // 試験環境（内部のアドレスに送れる設定）では、自己署名の証明書を受け付ける
    if cfg.outboundAllowPrivate then {
      props.put(s"mail.$proto.ssl.trust", "*"); props.put(s"mail.$proto.ssl.checkserveridentity", "false")
    } else props.put(s"mail.$proto.ssl.checkserveridentity", "true")
    val st = jakarta.mail.Session.getInstance(props).getStore(proto)
    st.connect(src.host, src.port, src.user, src.password)
    try f(st)
    catch
      // 相手が大きな長さを名乗ると、ライブラリが先にその大きさの配列を取ろうとする. サーバー全体を落とさず、この取り込みの失敗にする
      case e: OutOfMemoryError => throw new java.io.IOException("取り込み元の応答が大きすぎます", e)
    finally scala.util.Try(st.close())
  }

  /** 待ち（queued）の IMAP の取り込みを、どれかのノードが引き受けるまで定期的に確かめる。 */
  def loop(node: String): IO[Nothing] =
    Periodic.run(20.seconds, 10.seconds, ErrorCode.ImportWorkerFailed)(runNext(node) *> store.expireStale())
}

object Importer {

  /** 画面に見せる取り込み元（user (host)）. */
  def sourceLabel(s: ImapSource): String = s"${s.user} (${s.host})"

  /** 進まないまま接続が切れてよい回数（それを超えたら失敗にする）. */
  val MaxRetries = 8

  /** n 回目につなぎ直すまでの待ち時間（15 秒から倍に増やし、5 分まで）. */
  def backoff(n: Int): FiniteDuration = (15L << math.min(n - 1, 5)).seconds.min(5.minutes)

  /**
   * f を実行し、つなぎ直せば続けられる失敗（retryable）なら、待ってやり直す. 前の試みより進んでいれば失敗の回数を数え直し、
   * 進まないまま MaxRetries 回を超えたら、その失敗を投げる. stop が true になったら（取り消し）やり直さずに終える.
   * onWait（n 回目, 失敗, 待ち時間）が待つ.
   */
  def retrying(progress: () => Long,
               stop: () => Boolean,
               wait: Int => FiniteDuration,
               onWait: (Int, Throwable, FiniteDuration) => Unit)(f: => Unit): Unit = {
    var failures = 0
    var finished = false
    while !finished do {
      val before = progress()
      try { f; finished = true }
      catch {
        case e: Throwable if retryable(e) && !stop() =>
          failures = if progress() > before then 1 else failures + 1
          if failures > MaxRetries then throw e
          onWait(failures, e, wait(failures))
          finished = stop()
      }
    }
  }

  /** つなぎ直したときの続きの位置（終えたフォルダと、フォルダごとの次の UID）. */
  final class Resume {
    private val doneSet = scala.collection.mutable.Set.empty[String]
    private val next = scala.collection.mutable.Map.empty[String, Long]
    private var count = 0L

    /** 取り込んだ（重複・失敗も含む）通数. つなぎ直す前と比べて、進んだかを見る. */
    def processed: Long = count
    def done(folder: String): Boolean = doneSet(folder)
    def nextUid(folder: String): Long = next.getOrElse(folder, 1L)
    def advance(folder: String, uid: Long): Unit = { next(folder) = uid + 1; count += 1 }
    def finish(folder: String): Unit = doneSet += folder
  }

  /** 接続が切れたなど、つなぎ直せば続けられる失敗か（ログインの失敗・接続先の誤りは除く）. */
  def retryable(e: Throwable): Boolean = e match {
    case _: jakarta.mail.AuthenticationFailedException => false
    case _: IllegalArgumentException => false
    case _: java.net.UnknownHostException => false
    case _: jakarta.mail.FolderClosedException | _: jakarta.mail.StoreClosedException => true
    case _: java.io.IOException => true
    case e: jakarta.mail.MessagingException =>
      Option(e.getNextException).exists(retryable) ||
      Option(e.getMessage).exists(m => m.contains("BYE") || m.toLowerCase.contains("connection"))
    case _: org.eclipse.angus.mail.iap.ConnectionException => true
    case e: org.eclipse.angus.mail.iap.ProtocolException => e.getResponse != null && e.getResponse.isBYE
    case e => Option(e.getCause).exists(c => c != e && retryable(c))
  }

  /** [4バイトの長さ（ビッグエンディアン）][本体] の並びを分ける。形が正しくなければ None。 */
  def unframe(b: Array[Byte]): Option[List[Array[Byte]]] = {
    val out = scala.collection.mutable.ListBuffer.empty[Array[Byte]]
    var i = 0
    var ok = true
    while ok && i < b.length do
      if i + 4 > b.length then ok = false
      else {
        val n = ((b(i) & 0xff) << 24) | ((b(i + 1) & 0xff) << 16) | ((b(i + 2) & 0xff) << 8) | (b(i + 3) & 0xff)
        if n < 0 || i + 4 + n > b.length || out.size >= 10_000 then ok = false
        else { out += java.util.Arrays.copyOfRange(b, i + 4, i + 4 + n); i += 4 + n }
      }
    Option.when(ok)(out.toList)
  }

  /** 画面に見せる失敗の理由（パスワードなどを含めない）。 */
  def reason(e: Throwable): String = e match {
    case _: jakarta.mail.AuthenticationFailedException => "ユーザー名かパスワードが違います（Gmail はアプリ パスワードが必要です）"
    case e: IllegalArgumentException => Option(e.getMessage).getOrElse("接続先が正しくありません")
    case _: java.net.UnknownHostException => "サーバーが見つかりません"
    case e: jakarta.mail.MessagingException
        if Option(e.getNextException).exists(_.isInstanceOf[javax.net.ssl.SSLException]) =>
      "TLS で接続できませんでした（証明書を確かめてください）"
    case e: jakarta.mail.MessagingException if Option(e.getNextException).exists(_.isInstanceOf[java.io.IOException]) =>
      "サーバーにつながりませんでした"
    case e => Option(e.getMessage).map(_.replaceAll("[\r\n]+", " ").take(300)).getOrElse(e.getClass.getSimpleName)
  }
}
