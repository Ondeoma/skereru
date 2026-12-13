package skereru.storage

import cats.effect.*

/**
 * メッセージの本体の保存（内容から決まる ID で重複をまとめる）。
 * 保存時にデータの鍵で暗号化する（DB やストレージが漏れても中身は読めない. BlobCrypto・BlobKeys）。
 */
trait Blobs {

  /** 保存して ID を返す。 */
  def put(bytes: Array[Byte]): IO[String]
  def get(id: String): IO[Option[Array[Byte]]]

  /** 使われなくなった本体を消す（定期処理）。 */
  def purge(): IO[Int]

  /** 保存した形（暗号文）のまま読む. row は表 blob の data（DB に置いたもの）. 暗号化し直し（BlobRotation）で使う. */
  private[storage] def fetchRaw(id: String, row: Option[Array[Byte]]): IO[Option[Array[Byte]]]

  /** 保存した形のまま書く. 返すのは表 blob の data に入れるもの（外のストレージに置いたら None）. */
  private[storage] def storeRaw(id: String, data: Array[Byte]): IO[Option[Array[Byte]]]

  /** 外のストレージから消す（DB に置くときは何もしない）. */
  private[storage] def removeRaw(id: String): IO[Unit]
}
