package skereru.storage

import cats.effect.*

import java.nio.ByteBuffer
import java.nio.charset.StandardCharsets
import java.security.{MessageDigest, SecureRandom}
import javax.crypto.{Cipher, Mac}
import javax.crypto.spec.{GCMParameterSpec, SecretKeySpec}

/**
 * 本文の暗号化（AES-256-GCM）と ID（HMAC-SHA256。内容の推測に使えないよう秘密の鍵を使う）。
 * 鍵は BlobKeys（DB に包んで持つデータの鍵）から受け取る。暗号化し直しで鍵が増えたら refresh で読み直す
 * （知らない鍵の本文を開くときと、定期的に）。
 *
 * 形式:
 *   - SK2: "SK2" + 鍵の番号（4 バイト）+ iv（12）+ 暗号文。AAD は ID（別の ID の暗号文と入れ替えられない）
 *   - SK1: 前の版。"SK1" + iv + 暗号文。鍵は APP_SECRET から作ったもの（legacy-enc を順に試す）
 */
final class BlobCrypto(initial: BlobKeys.Ring, val enabled: Boolean, load: IO[BlobKeys.Ring]) {
  import BlobCrypto.*
  @volatile private var ring = initial
  private val rnd = new SecureRandom()

  /** 鍵を DB から読み直す. */
  def refresh: IO[Unit] = load.flatMap(r => IO { ring = r })

  /** 今の ID の鍵で作った ID と、その鍵の番号. */
  def id(bytes: Array[Byte]): (String, Int) = {
    val (kid, key) = ring.idKey
    (hmac(key, bytes), kid)
  }

  /** 今の鍵で暗号化する. 返すのは保存する中身と、使った鍵の番号（暗号化しないときは None）. */
  def seal(id: String, plain: Array[Byte]): (Array[Byte], Option[Int]) =
    if !enabled then (plain, None)
    else {
      val (kid, key) = ring.current
      val iv = new Array[Byte](12)
      rnd.nextBytes(iv)
      val c = Cipher.getInstance("AES/GCM/NoPadding")
      c.init(Cipher.ENCRYPT_MODE, key, new GCMParameterSpec(128, iv))
      c.updateAAD(id.getBytes(StandardCharsets.US_ASCII))
      (Sk2 ++ ByteBuffer.allocate(4).putInt(kid).array() ++ iv ++ c.doFinal(plain), Some(kid))
    }

  /**
   * 改ざんされていれば例外。知らない鍵の番号なら UnknownKey（refresh して開き直す）。
   * 暗号化が有効なら、暗号化されていないデータは受け付けない（ストレージに書ける攻撃者に、任意の本文を差し込ませない）。
   * 中身から ID を計算し直して照合する（ほかの ID の暗号文と入れ替えられていないか）。
   */
  def open(id: String, data: Array[Byte]): Array[Byte] = {
    val r = ring
    val plain =
      if data.length > 19 && data.take(3).sameElements(Sk2) then {
        val kid = ByteBuffer.wrap(data, 3, 4).getInt
        val key = r.enc.getOrElse(kid, throw new UnknownKey(id, kid))
        val c = Cipher.getInstance("AES/GCM/NoPadding")
        c.init(Cipher.DECRYPT_MODE, key, new GCMParameterSpec(128, data.slice(7, 19)))
        c.updateAAD(id.getBytes(StandardCharsets.US_ASCII))
        c.doFinal(data, 19, data.length - 19)
      } else if data.length > 15 && data.take(3).sameElements(Sk1) then openLegacy(r, id, data)
      else if enabled then throw new SecurityException(s"blob $id is not encrypted")
      else data
    val idBytes = id.getBytes(StandardCharsets.US_ASCII)
    if !r.ids.exists(k => MessageDigest.isEqual(hmac(k, plain).getBytes(StandardCharsets.US_ASCII), idBytes)) then
      throw new SecurityException(s"blob $id does not match its content")
    plain
  }

  /** open に同じ. 知らない鍵なら、鍵を読み直してから開き直す（ほかのノードが鍵を足したとき）. */
  def openIO(id: String, data: Array[Byte]): IO[Array[Byte]] =
    IO(open(id, data)).recoverWith { case _: UnknownKey => refresh *> IO(open(id, data)) }

  private def openLegacy(r: BlobKeys.Ring, id: String, data: Array[Byte]): Array[Byte] =
    r.legacy.iterator.map { key =>
      try {
        val c = Cipher.getInstance("AES/GCM/NoPadding")
        c.init(Cipher.DECRYPT_MODE, key, new GCMParameterSpec(128, data.slice(3, 15)))
        Some(c.doFinal(data, 15, data.length - 15))
      } catch { case _: javax.crypto.AEADBadTagException => None }
    }.collectFirst { case Some(p) => p }.getOrElse(throw new SecurityException(s"blob $id: no key opens it"))
}

object BlobCrypto {
  private val Sk1 = Array[Byte]('S', 'K', '1')
  private val Sk2 = Array[Byte]('S', 'K', '2')

  /** 本文の鍵の番号を知らない（ほかのノードが暗号化し直しで新しい鍵を足した）. */
  final class UnknownKey(id: String, kid: Int) extends SecurityException(s"blob $id: unknown key $kid")

  /** 鍵を読み込んで作る（起動のとき・試験）. */
  def load(xa: doobie.Transactor[IO], box: skereru.auth.SecretBox, secrets: List[String], enabled: Boolean)
    : IO[BlobCrypto] = {
    val l = BlobKeys.load(xa, box, secrets)
    l.map(new BlobCrypto(_, enabled, l))
  }

  private def hmac(key: SecretKeySpec, bytes: Array[Byte]): String = {
    val mac = Mac.getInstance("HmacSHA256")
    mac.init(key)
    mac.doFinal(bytes).map(b => f"${b & 0xff}%02x").mkString
  }

  /** 前の版で APP_SECRET から作っていた鍵（label は blob-enc・blob-id）. */
  private[storage] def legacyKey(label: String, secret: String): Array[Byte] =
    MessageDigest.getInstance("SHA-256").digest(s"skereru-$label:$secret".getBytes(StandardCharsets.UTF_8))
}
