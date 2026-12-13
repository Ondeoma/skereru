package skereru.storage

import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import skereru.auth.{SecretBox, SecretContext}

import java.security.SecureRandom
import java.util.Base64
import javax.crypto.spec.SecretKeySpec

/**
 * 保存したメッセージの鍵（エンベロープ暗号化. 表 blob_key）.
 * データの鍵は APP_SECRET の SecretBox で包んで持つ. APP_SECRET を入れ替えたら、起動のときの SecretRewrap が包み直す
 * （skereru.api.Secrets の blob_key.wrapped）. 本文は書き直さない.
 */
object BlobKeys {

  /**
   * 読み込んだ鍵. current は本文を暗号化する鍵、idKey は新しく ID を作る鍵.
   * enc・legacy・oldIds は読むときにも使う（前の鍵で暗号化した本文・前の鍵で作った ID）.
   */
  final case class Ring(
    current: (Int, SecretKeySpec),
    enc: Map[Int, SecretKeySpec],
    legacy: List[SecretKeySpec],
    idKey: (Int, SecretKeySpec),
    oldIds: List[SecretKeySpec]) {
    def ids: List[SecretKeySpec] = idKey._2 :: oldIds
  }

  /**
   * 鍵を読む. 表が空なら（この版で初めて起動したとき）、作って入れる:
   *   - enc: 新しい乱数の鍵
   *   - id: 今の APP_SECRET から前の版と同じ作り方をした鍵（前の版の ID がそのまま使える）
   *   - legacy-enc・legacy-id: 今と前（APP_SECRET_PREVIOUS）の APP_SECRET から作った鍵（前の版の本文を読む）
   * 複数のノードが同時に起動しても、作るのは 1 台だけ（トランザクションのアドバイザリーロック）.
   * 開けない鍵があれば起動を止める（APP_SECRET を変えたなら、前の値を APP_SECRET_PREVIOUS に入れる）.
   */
  def load(xa: Transactor[IO], box: SecretBox, secrets: List[String]): IO[Ring] =
    (sql"select pg_advisory_xact_lock(hashtext('skereru.blob_key'))".query[Unit].unique *>
      sql"select count(*) from blob_key".query[Int].unique.flatMap { n =>
        if n > 0 then FC.unit
        else {
          val rows =
            ("enc", random()) :: ("id", BlobCrypto.legacyKey("blob-id", secrets.head)) ::
              secrets.flatMap(s =>
                List(
                  "legacy-enc" -> BlobCrypto.legacyKey("blob-enc", s),
                  "legacy-id" -> BlobCrypto.legacyKey("blob-id", s)
                )
              )
          rows.zipWithIndex.traverse_ { case ((purpose, key), i) =>
            val id = i + 1
            val wrapped = box.encrypt(Base64.getEncoder.encodeToString(key), SecretContext.blobKey(id))
            sql"insert into blob_key (id, purpose, wrapped) values ($id, $purpose, $wrapped)".update.run
          }
        }
      } *>
      sql"select id, purpose, wrapped from blob_key order by id".query[(Int, String, String)].to[List])
      .transact(xa)
      .flatMap(rows => IO.fromEither(ring(box, rows)))

  /**
   * 新しい鍵を作る（全メールの暗号化し直しの始め. BlobRotation.request から）.
   * 新しいデータの鍵を足し、rekeyIds なら ID の鍵も新しくする（前の ID の鍵は legacy-id にして、照合にだけ使う）.
   */
  private[storage] def rotate(xa: Transactor[IO], box: SecretBox, rekeyIds: Boolean): IO[Unit] = {
    def insert(id: Int, purpose: String) = {
      val wrapped = box.encrypt(Base64.getEncoder.encodeToString(random()), SecretContext.blobKey(id))
      sql"insert into blob_key (id, purpose, wrapped) values ($id, $purpose, $wrapped)".update.run
    }
    (sql"select pg_advisory_xact_lock(hashtext('skereru.blob_key'))".query[Unit].unique *>
      sql"select coalesce(max(id), 0) from blob_key".query[Int].unique.flatMap { max =>
        insert(max + 1, "enc") *>
          (sql"update blob_key set purpose = 'legacy-id' where purpose = 'id'".update.run *> insert(max + 2, "id"))
            .whenA(rekeyIds)
      }).transact(xa)
  }

  /**
   * 使われなくなった鍵を消す（暗号化し直しが終わったあと）. 今の鍵と、まだ本体が使っている鍵は残す.
   * 前の版の鍵（legacy-enc・legacy-id）は、前の版の鍵の本体（enc_key・id_key が null）が無くなったら消す.
   */
  private[storage] def retire(xa: Transactor[IO]): IO[Int] =
    sql"""delete from blob_key k where
            (k.purpose = 'enc' and k.id <> (select max(id) from blob_key where purpose = 'enc')
              and not exists (select 1 from blob b where b.enc_key = k.id))
            or (k.purpose = 'legacy-enc' and not exists (select 1 from blob b where b.enc_key is null))
            or (k.purpose = 'legacy-id' and not exists (select 1 from blob b where b.id_key = k.id)
              and not exists (select 1 from blob b where b.id_key is null))""".update.run.transact(xa)

  private def ring(box: SecretBox, rows: List[(Int, String, String)]): Either[Throwable, Ring] =
    rows.traverse { case (id, purpose, wrapped) =>
      box.decrypt(wrapped, SecretContext.blobKey(id))
        .map { k =>
          val alg = if purpose.endsWith("id") then "HmacSHA256" else "AES"
          (id, purpose, new SecretKeySpec(Base64.getDecoder.decode(k), alg))
        }
        .toRight(new IllegalStateException(
          s"保存したメッセージの鍵 $id を開けません（APP_SECRET を変えたなら、前の値を APP_SECRET_PREVIOUS に入れてください）"
        ))
    }.flatMap { keys =>
      def of(p: String) = keys.collect { case (id, `p`, k) => (id, k) }
      val enc = of("enc")
      (enc.lastOption, of("id").headOption) match {
        case (Some(current), Some(idKey)) =>
          Right(Ring(current, enc.toMap, of("legacy-enc").map(_._2), idKey, of("legacy-id").map(_._2)))
        case _ => Left(new IllegalStateException("保存したメッセージの鍵（blob_key）がそろっていません"))
      }
    }

  private def random(): Array[Byte] = {
    val b = new Array[Byte](32)
    new SecureRandom().nextBytes(b)
    b
  }
}
