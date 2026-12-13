package skereru.storage

import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import skereru.auth.SecretBox

import java.time.Instant
import scala.concurrent.duration.*

/**
 * 全メールの暗号化し直し（管理者が頼んだときだけ. 表 blob_rotation）.
 * request で新しいデータの鍵（と、rekeyIds なら新しい ID の鍵）を作り、裏の処理（run. JobLock で 1 台だけ）が
 * 今の鍵で暗号化していない本体を、開いて今の鍵で暗号化し直す. ID が変わるときは、参照（message・upload・outbound）も付け替える.
 *
 * ほかのノードは、鍵を読み直すまで（BlobCrypto.refresh. 1 分ごと）前の鍵で書くことがある. そのため、頼んでから
 * SettleTime がたつまでは、終わっても最初から見直す. そのあとで、使われなくなった鍵を消す（BlobKeys.retire）.
 * 開けなかった本体があれば、鍵は消さずに止める（件数を status で返す）.
 *
 * 鍵が DB と一緒に漏れたときは、APP_SECRET を入れ替えて（前の値を APP_SECRET_PREVIOUS に）起動し直したあと、
 * rekeyIds を付けて頼む（データの鍵も ID の鍵も新しくなる）.
 */
final class BlobRotation(xa: Transactor[IO], box: SecretBox, blobs: Blobs, crypto: BlobCrypto) {
  import BlobRotation.*

  /** 新しい鍵を作って、暗号化し直しを始める（前のものが途中なら、初めからやり直す）. */
  def request(rekeyIds: Boolean): IO[Unit] =
    BlobKeys.rotate(xa, box, rekeyIds) *>
      sql"""insert into blob_rotation (id, rekey_ids) values (1, $rekeyIds)
            on conflict (id) do update set rekey_ids = excluded.rekey_ids, requested_at = now(), finished_at = null,
              cursor_id = null, done = 0, failed = 0""".update.run.transact(xa) *>
      crypto.refresh

  /** 進み具合（頼んだことが無ければ None）. remaining は今の鍵になっていない本体の数. */
  def status: IO[Option[Status]] =
    crypto.refresh *> {
      val (encKey, idKey) = current
      sql"""select r.rekey_ids, r.requested_at, r.finished_at, r.done, r.failed,
              (select count(*) from blob b where b.enc_key is distinct from $encKey
                 or (r.rekey_ids and b.id_key is distinct from $idKey))
            from blob_rotation r""".query[Status].option.transact(xa)
    }

  /**
   * 裏の処理（JobLock を取ったノードだけ. 定期的に呼ぶ）. budget の間、Batch 件ずつ暗号化し直す.
   * 返すのは、この回に暗号化し直した数.
   */
  def run(budget: FiniteDuration = 4.minutes): IO[Int] =
    IO.monotonic.flatMap { start =>
      def loop(total: Int): IO[Int] =
        step.flatMap { n =>
          IO.monotonic.flatMap(now => if n > 0 && now - start < budget then loop(total + n) else IO.pure(total + n))
        }
      crypto.refresh *> loop(0)
    }

  /** 1 回分（Batch 件）. 返すのは処理した数（0 なら、この回はもう無い）. */
  private def step: IO[Int] =
    sql"select rekey_ids, requested_at, finished_at, cursor_id from blob_rotation"
      .query[(Boolean, Instant, Option[Instant], Option[String])].option.transact(xa).flatMap {
        case Some((rekey, requested, None, cursor)) =>
          val (encKey, idKey) = current
          sql"""select id, data from blob
                where (enc_key is distinct from $encKey or ($rekey and id_key is distinct from $idKey))
                  and ($cursor::text is null or id > $cursor)
                order by id limit $Batch""".query[(String, Option[Array[Byte]])].to[List].transact(xa).flatMap {
            case Nil => finish(requested)
            case rows =>
              rows.traverse((id, data) =>
                reseal(id, data).attempt.flatMap {
                  case Right(_) => IO.pure(true)
                  case Left(e) =>
                    sbirds.observe.Log.report(skereru.core.ErrorCode.BlobRotationFailed, s"blob $id: $e", e).as(false)
                }
              ).flatMap { results =>
                val ok = results.count(identity)
                sql"""update blob_rotation set cursor_id = ${rows.last._1}, done = done + $ok,
                        failed = failed + ${results.size - ok}""".update.run.transact(xa).as(rows.size)
              }
          }
        case _ => IO.pure(0)
      }

  /**
   * 1 周が終わった. 開けなかったものがあれば止める. 頼んでから SettleTime がたっていなければ、最初から見直す
   * （ほかのノードが前の鍵で書いたもの）. たっていれば、使われなくなった鍵を消して終える.
   */
  private def finish(requested: Instant): IO[Int] =
    sql"select failed from blob_rotation".query[Long].unique.transact(xa).flatMap { failed =>
      IO.realTimeInstant.flatMap { now =>
        if failed > 0 then sql"update blob_rotation set finished_at = now()".update.run.transact(xa).as(0)
        else if now.isBefore(requested.plusSeconds(SettleTime.toSeconds)) then
          sql"update blob_rotation set cursor_id = null".update.run.transact(xa).as(0)
        else
          BlobKeys.retire(xa) *> sql"update blob_rotation set finished_at = now()".update.run.transact(xa) *>
            crypto.refresh.as(0)
      }
    }

  /** 1 件を開いて、今の鍵で暗号化し直す. ID が変わるなら、新しい ID で入れて参照を付け替え、前のものを消す. */
  private def reseal(id: String, row: Option[Array[Byte]]): IO[Unit] =
    blobs.fetchRaw(id, row).flatMap {
      case None => IO.unit // 外のストレージに無い（消えかけのもの）. purge に任せる
      case Some(raw) =>
        crypto.openIO(id, raw).flatMap { plain =>
          val (newId, idKey) = crypto.id(plain)
          val (data, encKey) = crypto.seal(newId, plain)
          blobs.storeRaw(newId, data).flatMap { stored =>
            if newId == id then
              sql"update blob set data = $stored, enc_key = $encKey, id_key = $idKey where id = $id".update.run
                .transact(xa).void
            else
              (sql"select 1 from blob where id = $id for update".query[Int].option *>
                sql"""insert into blob (id, size, data, enc_key, id_key) values ($newId, ${plain.length.toLong}, $stored, $encKey, $idKey)
                      on conflict (id) do nothing""".update.run *>
                List("message", "upload", "outbound").traverse_(t =>
                  (fr"update" ++ Fragment.const(t) ++ fr"set blob_id = $newId where blob_id = $id").update.run
                ) *>
                sql"delete from blob where id = $id".update.run).transact(xa) *> blobs.removeRaw(id).attempt.void
          }
        }
    }

  private def current: (Option[Int], Int) =
    (crypto.seal("", Array.emptyByteArray)._2, crypto.id(Array.emptyByteArray)._2)
}

object BlobRotation {
  private val Batch = 200

  /** ほかのノードが鍵を読み直すまでの余裕（BlobCrypto.refresh の間隔より長く）. */
  val SettleTime: FiniteDuration = 10.minutes

  final case class Status(
    rekeyIds: Boolean,
    requestedAt: Instant,
    finishedAt: Option[Instant],
    done: Long,
    failed: Long,
    remaining: Long)
}
