package skereru.mail

import jakarta.mail.{AuthenticationFailedException, FolderClosedException, MessagingException}
import munit.FunSuite

import scala.concurrent.duration.*

/** IMAP の取り込みで、接続が切れたときのつなぎ直し（DB もサーバーも使わない）. */
class ImporterRetrySpec extends FunSuite {

  private val bye = new MessagingException("* BYE System Error", new org.eclipse.angus.mail.iap.ConnectionException())

  test("つなぎ直せる失敗と、そうでない失敗を分ける") {
    assert(Importer.retryable(bye))
    assert(Importer.retryable(new FolderClosedException(null)))
    assert(Importer.retryable(new MessagingException("x", new java.net.SocketTimeoutException())))
    assert(!Importer.retryable(new AuthenticationFailedException("no")))
    assert(!Importer.retryable(new IllegalArgumentException("接続先が正しくありません")))
  }

  test("待ち時間は 15 秒から倍に増え、5 分で止まる") {
    assertEquals((1 to 7).map(Importer.backoff).toList, List(15, 30, 60, 120, 240, 300, 300).map(_.seconds))
  }

  test("続きの位置: フォルダごとの次の UID と、終えたフォルダ") {
    val r = new Importer.Resume
    assertEquals(r.nextUid("INBOX"), 1L)
    r.advance("INBOX", 41); r.advance("INBOX", 42)
    assertEquals((r.nextUid("INBOX"), r.processed, r.done("INBOX")), (43L, 2L, false))
    r.finish("INBOX")
    assert(r.done("INBOX"))
  }

  /** 切れる回数を決めた取り込み（進む通数も決める）. 待ちは記録だけする. */
  private def run(fails: Int, progressEach: Int, ex: Throwable = bye): (Int, List[Int], Option[Throwable]) = {
    var calls = 0
    var done = 0L
    val waits = List.newBuilder[Int]
    val r = scala.util.Try(Importer.retrying(() => done, () => false, Importer.backoff, (n, _, _) => waits += n) {
      calls += 1
      done += progressEach
      if calls <= fails then throw ex
    })
    (calls, waits.result(), r.failed.toOption)
  }

  test("切れても、進んでいる間はつなぎ直して最後まで取り込む") {
    val (calls, waits, err) = run(fails = 20, progressEach = 1)
    assertEquals((calls, err), (21, None))
    assert(waits.forall(_ == 1), waits) // 進んでいるので、毎回 1 回目として数え直す
  }

  test("進まないまま切れ続けたら、MaxRetries 回つなぎ直した後に失敗する") {
    val (calls, waits, err) = run(fails = 100, progressEach = 0)
    assertEquals(calls, Importer.MaxRetries + 1)
    assertEquals(waits, (1 to Importer.MaxRetries).toList)
    assertEquals(err, Some(bye))
  }

  test("ログインの失敗はつなぎ直さない") {
    val auth = new AuthenticationFailedException("no")
    val (calls, waits, err) = run(fails = 1, progressEach = 0, ex = auth)
    assertEquals((calls, waits, err), (1, Nil, Some(auth)))
  }
}
