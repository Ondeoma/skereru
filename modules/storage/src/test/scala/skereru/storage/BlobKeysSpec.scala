package skereru.storage

import cats.effect.*
import cats.effect.unsafe.implicits.global
import doobie.*
import doobie.implicits.*
import munit.FunSuite
import skereru.db.MailStore
import skereru.auth.{SecretBox, SecretContext}

import java.nio.charset.StandardCharsets.UTF_8
import javax.crypto.Cipher
import javax.crypto.spec.{GCMParameterSpec, SecretKeySpec}

/** 保存したメッセージの鍵（エンベロープ暗号化）. TEST_DATABASE_URL があるときだけ流す（専用のスキーマを作って消す）. */
class BlobKeysSpec extends FunSuite {
  private val old = "old-app-secret-0123456789-abcdefghijkl"
  private val now = "new-app-secret-0123456789-abcdefghijkl"

  private def withXa(body: Transactor[IO] => Unit): Unit =
    sys.env.get("TEST_DATABASE_URL") match {
      case None => ()
      case Some(url) =>
        val user = sys.env.getOrElse("TEST_DATABASE_USER", "skereru")
        val pass = sys.env.getOrElse("TEST_DATABASE_PASSWORD", "skereru")
        val schema = s"blob_key_${java.util.UUID.randomUUID().toString.replace("-", "")}"
        val base = Transactor.fromDriverManager[IO]("org.postgresql.Driver", url, user, pass, None)
        val sep = if url.contains("?") then "&" else "?"
        val xa = Transactor.fromDriverManager[IO](
          "org.postgresql.Driver",
          s"$url${sep}currentSchema=$schema",
          user,
          pass,
          None
        )
        sql"create schema ${Fragment.const(schema)}".update.run.transact(base).unsafeRunSync()
        try {
          // 本体と参照の表（V1 の必要な列だけ）と、V12 そのもの
          List(
            "create table blob (id text primary key, size bigint not null, data bytea, created_at timestamptz not null default now())",
            "create table message (id int primary key, blob_id text not null references blob(id))",
            "create table upload (id int primary key, blob_id text not null references blob(id))",
            "create table outbound (id int primary key, blob_id text not null references blob(id))",
            scala.io.Source.fromResource("db/migration/V12__blob_key.sql").mkString
          ).foreach(ddl => Fragment.const(ddl).update.run.transact(xa).unsafeRunSync())
          body(xa)
        } finally sql"drop schema if exists ${Fragment.const(schema)} cascade".update.run.transact(base).unsafeRunSync()
    }

  private def loadCrypto(xa: Transactor[IO], box: SecretBox, secrets: List[String]) =
    BlobCrypto.load(xa, box, secrets, enabled = true).unsafeRunSync()

  /** 前の版の本文（SK1. 鍵は APP_SECRET から作ったもの）. */
  private def sk1(secret: String, plain: Array[Byte]): Array[Byte] = {
    val iv = Array.fill[Byte](12)(7)
    val c = Cipher.getInstance("AES/GCM/NoPadding")
    c.init(
      Cipher.ENCRYPT_MODE,
      new SecretKeySpec(BlobCrypto.legacyKey("blob-enc", secret), "AES"),
      new GCMParameterSpec(128, iv)
    )
    Array[Byte]('S', 'K', '1') ++ iv ++ c.doFinal(plain)
  }

  test("初めての起動で鍵を作る. 前の版の本文と ID がそのまま使え、新しい本文は SK2 で書く") {
    withXa { xa =>
      val box = SecretBox(old)
      val crypto = loadCrypto(xa, box, List(old))
      val body = "Subject: hi\r\n\r\nhello".getBytes(UTF_8)
      val oldId = {
        val mac = javax.crypto.Mac.getInstance("HmacSHA256")
        mac.init(new SecretKeySpec(BlobCrypto.legacyKey("blob-id", old), "HmacSHA256"))
        mac.doFinal(body).map(b => f"${b & 0xff}%02x").mkString
      }
      assertEquals(crypto.id(body)._1, oldId)
      assertEquals(crypto.open(oldId, sk1(old, body)).toSeq, body.toSeq)

      val enc = crypto.seal(oldId, body)._1
      assertEquals(new String(enc.take(3), UTF_8), "SK2")
      assertEquals(crypto.open(oldId, enc).toSeq, body.toSeq)
      // 別の ID の本文と入れ替えたものは開けない（AAD が ID）
      val other = "other".getBytes(UTF_8)
      intercept[Exception](crypto.open(crypto.id(other)._1, enc))
      // 暗号化していない本文は受け付けない
      intercept[SecurityException](crypto.open(oldId, body))

      // 2 回目の起動は作らずに読む（同じ鍵）
      val again = loadCrypto(xa, box, List(old))
      assertEquals(again.open(oldId, enc).toSeq, body.toSeq)
      assertEquals(
        sql"select count(*) from blob_key where purpose = 'enc'".query[Int].unique.transact(xa).unsafeRunSync(),
        1
      )
    }
  }

  test("APP_SECRET を入れ替えたら、鍵を包み直すだけで本文も ID もそのまま読める. 前の値が無ければ起動しない") {
    withXa { xa =>
      val before = loadCrypto(xa, SecretBox(old), List(old))
      val body = "body".getBytes(UTF_8)
      val id = before.id(body)._1
      val enc = before.seal(id, body)._1

      // 前の値を入れずに新しい値で起動すると、鍵を開けないので止まる
      intercept[IllegalStateException](BlobKeys.load(xa, SecretBox(now), List(now)).unsafeRunSync())

      // 起動のときの書き直し（SecretRewrap と同じ: 前の鍵で開いて今の鍵で包み直す）
      val rotating = SecretBox(now, List(old))
      val rows = sql"select id, wrapped from blob_key".query[(Int, String)].to[List].transact(xa).unsafeRunSync()
      rows.foreach { (kid, w) =>
        val v = rotating.rewrite(w, SecretContext.blobKey(kid)).get
        sql"update blob_key set wrapped = $v where id = $kid".update.run.transact(xa).unsafeRunSync()
      }

      // 前の値を外しても読める. ID も変わらない
      val after = loadCrypto(xa, SecretBox(now), List(now))
      assertEquals(after.open(id, enc).toSeq, body.toSeq)
      assertEquals(after.id(body)._1, id)
    }
  }

  test("前の版のうちに APP_SECRET を変えるときは、前の値を APP_SECRET_PREVIOUS に入れれば前の本文も読める") {
    withXa { xa =>
      val body = "legacy".getBytes(UTF_8)
      val crypto = loadCrypto(xa, SecretBox(now, List(old)), List(now, old))
      val oldId = {
        val mac = javax.crypto.Mac.getInstance("HmacSHA256")
        mac.init(new SecretKeySpec(BlobCrypto.legacyKey("blob-id", old), "HmacSHA256"))
        mac.doFinal(body).map(b => f"${b & 0xff}%02x").mkString
      }
      assertEquals(crypto.open(oldId, sk1(old, body)).toSeq, body.toSeq)
    }
  }

  test("全メールの暗号化し直し: 新しい鍵で暗号化し直し、ID と参照を付け替え、前の版の本文も移し、使われなくなった鍵を消す") {
    withXa { xa =>
      val box = SecretBox(old)
      val c = loadCrypto(xa, box, List(old))
      // ほかのノード（暗号化し直しの前に鍵を読んだもの）
      val other = loadCrypto(xa, box, List(old))
      val store = new MailStore(xa)
      val blobs = new PgBlobs(store, c, new BlobCache(1024 * 1024))
      val bodies = List("a", "b", "c").map(_.getBytes(UTF_8))
      val ids = bodies.map(b => blobs.put(b).unsafeRunSync())
      // 前の版の本文（SK1. 鍵の番号は null）
      val legacyBody = "legacy".getBytes(UTF_8)
      val legacyId = {
        val mac = javax.crypto.Mac.getInstance("HmacSHA256")
        mac.init(new SecretKeySpec(BlobCrypto.legacyKey("blob-id", old), "HmacSHA256"))
        mac.doFinal(legacyBody).map(b => f"${b & 0xff}%02x").mkString
      }
      sql"insert into blob (id, size, data) values ($legacyId, 6, ${sk1(old, legacyBody)})".update.run.transact(xa)
        .unsafeRunSync()
      (ids :+ legacyId).zipWithIndex.foreach((id, i) =>
        sql"insert into message values ($i, $id)".update.run.transact(xa).unsafeRunSync()
      )
      sql"insert into upload values (1, ${ids.head})".update.run.transact(xa).unsafeRunSync()

      val rotation = new BlobRotation(xa, box, blobs, c)
      rotation.request(rekeyIds = true).unsafeRunSync()
      assertEquals(rotation.run().unsafeRunSync(), 4)
      assertEquals(rotation.status.unsafeRunSync().map(s => (s.done, s.failed, s.remaining)), Some((4L, 0L, 0L)))
      // 待つ時間（SettleTime）がたつまでは終えない
      assertEquals(rotation.status.unsafeRunSync().flatMap(_.finishedAt), None)

      val refs = sql"select blob_id from message order by id".query[String].to[List].transact(xa).unsafeRunSync()
      assert(refs.forall(r => !(ids :+ legacyId).contains(r)), refs)
      assertEquals(
        refs.map(r => blobs.get(r).unsafeRunSync().map(new String(_, UTF_8))),
        List("a", "b", "c", "legacy").map(Some(_))
      )
      assertEquals(sql"select blob_id from upload".query[String].unique.transact(xa).unsafeRunSync(), refs.head)
      assertEquals(sql"select count(*) from blob".query[Int].unique.transact(xa).unsafeRunSync(), 4)
      // ほかのノードは、知らない鍵の本文を開くときに鍵を読み直す
      val raw = sql"select data from blob where id = ${refs(1)}".query[Array[Byte]].unique.transact(xa).unsafeRunSync()
      assertEquals(new String(other.openIO(refs(1), raw).unsafeRunSync(), UTF_8), "b")

      // 待つ時間がたったら、使われなくなった鍵（前のデータの鍵・前の ID の鍵・前の版の鍵）を消して終える
      sql"update blob_rotation set requested_at = now() - interval '1 hour'".update.run.transact(xa).unsafeRunSync()
      rotation.run().unsafeRunSync()
      assert(rotation.status.unsafeRunSync().flatMap(_.finishedAt).isDefined)
      assertEquals(
        sql"select purpose from blob_key order by purpose".query[String].to[List].transact(xa).unsafeRunSync(),
        List("enc", "id")
      )
      assertEquals(refs.map(r => blobs.get(r).unsafeRunSync().map(new String(_, UTF_8))).flatten.size, 4)
    }
  }
}
