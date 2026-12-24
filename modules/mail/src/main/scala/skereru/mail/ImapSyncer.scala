package skereru.mail

import sbirds.db.*
import sbirds.observe.Log

import cats.effect.*
import cats.effect.std.Dispatcher
import cats.syntax.all.*
import io.circe.parser.decode
import io.circe.syntax.*
import skereru.auth.{SecretBox, SecretContext}
import skereru.core.ErrorCode
import skereru.db.*
import skereru.shared.*

import java.util.UUID
import scala.concurrent.duration.*

/**
 * IMAP の定期的な同期: ほかのメールサービスのすべてのフォルダから、直近（ImapSync.WindowDays 日）のメールを、決めた間隔で取り込む.
 * 取り込むだけの一方向（取り込み元で消した・既読にしたものは反映しない）. 取り込み元のメールは変えない（読むだけで開き、既読にしない）.
 * 見たメール（フォルダ・UIDVALIDITY・UID）を覚えるので、skereru で移したり消したりしたメールを取り込み直さない.
 * 接続情報は暗号化して持ち続ける（同期を消すと消える）.
 */
final class ImapSyncer(importer: Importer,
                       store: ImapSyncStore,
                       box: SecretBox,
                       log: String => Unit,
                       notify: UUID => IO[Unit]) {

  private def invalid(m: String) = Left((ErrorCode.ImapSyncInvalid, m))

  private def checkInterval(m: Int): Either[(ErrorCode, String), Int] =
    Either.cond(ImapSync.Intervals.contains(m), m, (ErrorCode.ImapSyncInvalid, "同期の間隔が正しくありません"))

  /** 同期を作る（ログインできるか先に確かめる）. 最初の同期は、次の定期処理ですぐに動く. */
  def create(userId: UUID, r: ImapSyncReq): IO[Either[(ErrorCode, String), ImapSyncDto]] =
    checkInterval(r.intervalMinutes) match {
      case Left(e) => IO.pure(Left(e))
      case Right(interval) =>
        importer.checkLogin(ImapSource(r.host, r.port, r.user, r.password)).flatMap {
          case Left(e) => IO.pure(invalid(e))
          case Right(src) =>
            val id = UUID.randomUUID()
            store.create(id, userId, Importer.sourceLabel(src), encrypt(id, src), interval)
              .map(_.toRight((ErrorCode.ImapSyncLimit, ErrorCode.ImapSyncLimit.message)))
        }
    }

  /** 間隔・有効・パスワードを変える（パスワードは、ログインできるか先に確かめる）. */
  def update(userId: UUID, id: UUID, r: ImapSyncUpdateReq): IO[Either[(ErrorCode, String), ImapSyncDto]] =
    r.intervalMinutes.traverse(checkInterval) match {
      case Left(e) => IO.pure(Left(e))
      case Right(interval) =>
        val secret: IO[Either[(ErrorCode, String), Option[String]]] =
          r.password.filter(_.nonEmpty) match {
            case None => IO.pure(Right(None))
            case Some(pw) =>
              store.secret(userId, id).flatMap {
                case None => IO.pure(Left((ErrorCode.ImapSyncNotFound, ErrorCode.ImapSyncNotFound.message)))
                case Some(enc) =>
                  decrypt(id, enc) match {
                    case Left(e) => IO.pure(invalid(e.getMessage))
                    case Right(src) =>
                      importer.checkLogin(src.copy(password =
                        pw
                      )).map(_.fold(invalid, s => Right(Some(encrypt(id, s)))))
                  }
              }
          }
        secret.flatMap(_.flatTraverse(sec =>
          store.update(userId, id, interval, r.enabled, sec)
            .map(_.toRight((ErrorCode.ImapSyncNotFound, ErrorCode.ImapSyncNotFound.message)))
        ))
    }

  private def encrypt(id: UUID, s: ImapSource): String = box.encrypt(s.asJson.noSpaces, SecretContext.imapSync(id))

  private def decrypt(id: UUID, enc: String): Either[Throwable, ImapSource] =
    box.decrypt(enc, SecretContext.imapSync(id)).toRight(new IllegalStateException("接続情報を読めません"))
      .flatMap(decode[ImapSource](_))

  // ---------------------------------------------------------------- 定期処理

  /** 時刻が来た同期を、Parallel 件ずつ、それぞれ最大 max 件まで進める（遅い取り込み元が 1 つあっても、ほかの人の同期を止めない）. */
  def runDue(node: String, max: Int = 10): IO[Unit] = {
    def worker(left: Int): IO[Unit] =
      store.claim(node).flatMap {
        case None => IO.unit
        case Some(job) => runOne(job, node) *> worker(left - 1).whenA(left > 1)
      }
    List.fill(ImapSyncer.Parallel)(worker(max)).parSequence_
  }

  /** 1件を同期して、結果を残す（失敗が続いたら止める）. */
  private def runOne(job: ImapSyncJob, node: String): IO[Unit] =
    IO.fromEither(decrypt(job.id, job.secret)).flatMap(src => sync(job, src, node)).attempt.flatMap {
      case Right(n) =>
        store.finish(job.id, n, None) *>
          IO(log(s"IMAP の同期 ${job.id}: $n 件を取り込みました")).whenA(n > 0) *> notify(job.userId).whenA(n > 0)
      case Left(e) =>
        val why = Importer.reason(e)
        Log.report(ErrorCode.ImapSyncFailed, s"${job.id}: $e", e) *>
          store.finish(job.id, 0, Some(why)).flatMap(stopped =>
            IO(log(s"IMAP の同期 ${job.id}: 失敗が ${ImapSync.MaxFailures} 回続いたので止めました（$why）")).whenA(stopped)
          )
    }

  /**
   * すべてのフォルダの、直近のメールのうち、まだ見ていないものを取り込む. 取り込んだ数を返す.
   * 長く掛かるときは SoftLimit で切りのよい所までにし、残りは次の同期で取り込む. 相手の応答が遅くて終わらなければ、HardLimit で接続を切る.
   */
  private def sync(job: ImapSyncJob, src: ImapSource, node: String): IO[Int] = Dispatcher.sequential[IO].use { d =>
    val sockets = new java.util.concurrent.ConcurrentLinkedQueue[java.net.Socket]
    val cut = IO.sleep(ImapSyncer.HardLimit) *>
      IO.blocking(sockets.forEach(s => scala.util.Try(s.close())))
    val until = System.nanoTime() + ImapSyncer.SoftLimit.toNanos
    val over = () => System.nanoTime() - until > 0
    cut.background.surround(IO.blocking {
      import jakarta.mail.*
      import jakarta.mail.search.{ComparisonTerm, ReceivedDateTerm}
      val b = new Bridge(d)
      def run[A](io: IO[A]): A = b.run(io)
      val boxes = new importer.Boxes(job.userId)
      val since = java.util.Date.from(java.time.Instant.now().minusSeconds(ImapSync.WindowDays * 86400L))
      var imported = 0
      importer.withStore(src, s => { sockets.add(s); () }) { st =>
        importer.eachFolder(st, over) { (f, t, onlyIfNew) =>
          val name = f.getFullName
          val uf = f.asInstanceOf[UIDFolder]
          val validity = uf.getUIDValidity
          // SINCE は日付の単位（前の日の 0 時から）. UID はまとめて取ってから、見たものを除く
          val found = f.search(new ReceivedDateTerm(ComparisonTerm.GE, since))
          val fp = new FetchProfile(); fp.add(UIDFolder.FetchProfileItem.UID)
          f.fetch(found, fp)
          val seen = run(store.seen(job.id, name, validity, found.map(uf.getUID).toList))
          val fresh = found.filterNot(m => seen(uf.getUID(m)))
          val keys = scala.collection.mutable.ListBuffer.empty[SeenKey]
          importer.importMessages(job.userId, f, fresh, t, onlyIfNew, boxes, b, over)(
            // 取り込めなかったもの（容量の上限など）は覚えず、次の同期でもう一度試す
            (m, outcome) =>
              if outcome == ImportOutcome.Imported || outcome == ImportOutcome.Duplicate then
                keys += SeenKey(name, validity, uf.getUID(m)),
            (ok, _, _) => {
              imported += ok
              run(store.markSeen(job.id, keys.toList) *> store.extend(job.id, node))
              keys.clear()
            }
          )
        }
      }
      imported
    })
  }

  /** 時刻が来た同期を、定期的に進める. 古い「見た」記録も消す. */
  def loop(node: String): IO[Nothing] =
    Periodic.run(30.seconds, 15.seconds, ErrorCode.ImapSyncWorkerFailed)(runDue(node) *> store.purgeSeen().void)
}

object ImapSyncer {

  /** 同時に進める同期の数（1 つのノードで）. */
  private val Parallel = 3

  /** 1 件の同期に掛ける時間の目安（超えたら、50 通の区切りで次の同期に回す）と、接続を切るまでの時間. */
  private val SoftLimit = 10.minutes
  private val HardLimit = 14.minutes
}
