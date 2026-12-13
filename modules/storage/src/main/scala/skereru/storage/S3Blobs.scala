package skereru.storage

import cats.effect.*
import cats.syntax.all.*
import fs2.{Chunk, Stream}
import fs2.io.file.Files
import sbirds.storage.{BlobStore, S3BlobStore, S3Config}
import skereru.db.MailStore

/**
 * S3 互換ストレージに置く（大きな環境向け. DB には ID と大きさだけ）. 読み書きは sbirds-lib の S3BlobStore.
 * lib の put はファイルから送るので、暗号化した本体をいったん一時ファイルに書く.
 */
final class S3Blobs(files: BlobStore, store: MailStore, crypto: BlobCrypto, cache: BlobCache) extends Blobs {
  private def key(id: String) = s"blobs/${id.take(2)}/$id"

  def put(bytes: Array[Byte]): IO[String] = {
    val (id, idKey) = crypto.id(bytes)
    val (data, encKey) = crypto.seal(id, bytes)
    storeRaw(id, data) *> store.putBlob(id, bytes.length.toLong, None, encKey, idKey).as(id)
  }

  def get(id: String): IO[Option[Array[Byte]]] =
    cache.get(id) match {
      case Some(b) => IO.pure(Some(b))
      case None =>
        store.blobData(id).flatMap {
          case None => IO.pure(None)
          case Some(row) => fetchRaw(id, row).flatMap(_.traverse(crypto.openIO(id, _)))
        }.flatTap(_.traverse_(b => IO(cache.put(id, b))))
    }

  def purge(): IO[Int] =
    store.purgeBlobs(1000).flatTap(_.traverse_(id => files.delete(key(id)).attempt)).map(_.size)

  /** row があれば DB に置いた古いもの. 無ければ外のストレージから読む. */
  private[storage] def fetchRaw(id: String, row: Option[Array[Byte]]): IO[Option[Array[Byte]]] =
    row.fold(files.get(key(id)).flatMap(_.traverse(_._2.compile.to(Array))))(d => IO.pure(Some(d)))

  /** lib の put はファイルから送るので、いったん一時ファイルに書く. */
  private[storage] def storeRaw(id: String, data: Array[Byte]): IO[Option[Array[Byte]]] =
    Files[IO].tempFile.use { tmp =>
      Stream.chunk(Chunk.array(data)).through(Files[IO].writeAll(tmp)).compile.drain *>
        files.put(key(id), tmp, "application/octet-stream")
    }.as(None)

  private[storage] def removeRaw(id: String): IO[Unit] = files.delete(key(id)).void
}

object S3Blobs {
  def resource(cfg: S3Config, store: MailStore, crypto: BlobCrypto, cache: BlobCache): Resource[IO, S3Blobs] =
    S3BlobStore.resource(cfg).evalTap(_.ensureBucket).map(new S3Blobs(_, store, crypto, cache))
}
