package skereru.storage

import cats.effect.*
import cats.syntax.all.*
import skereru.db.MailStore

/** PostgreSQL に置く（既定。冗長化は Patroni に任せる）。 */
final class PgBlobs(store: MailStore, crypto: BlobCrypto, cache: BlobCache) extends Blobs {
  def put(bytes: Array[Byte]): IO[String] = {
    val (id, idKey) = crypto.id(bytes)
    val (data, encKey) = crypto.seal(id, bytes)
    store.putBlob(id, bytes.length.toLong, Some(data), encKey, idKey).as(id)
  }

  def get(id: String): IO[Option[Array[Byte]]] =
    cache.get(id) match {
      case Some(b) => IO.pure(Some(b))
      case None =>
        store.blobData(id).flatMap(_.flatten.traverse(crypto.openIO(id, _))).flatTap(_.traverse_(b =>
          IO(cache.put(id, b))
        ))
    }

  def purge(): IO[Int] = store.purgeBlobs(1000).map(_.size)

  private[storage] def fetchRaw(id: String, row: Option[Array[Byte]]): IO[Option[Array[Byte]]] = IO.pure(row)
  private[storage] def storeRaw(id: String, data: Array[Byte]): IO[Option[Array[Byte]]] = IO.pure(Some(data))
  private[storage] def removeRaw(id: String): IO[Unit] = IO.unit
}
