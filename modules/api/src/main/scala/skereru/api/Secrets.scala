package skereru.api

import cats.effect.*
import doobie.Transactor
import sbirds.db.JobLock
import sbirds.http.SecretRewrap
import skereru.auth.SecretBox

/**
 * 起動のときの、平文の秘密の値の移し替えと、暗号文の書き直し（SecretRewrap. JobLock で 1 台だけ）.
 * 文脈は skereru.auth.SecretContext と同じ表・列・行の鍵.
 */
object Secrets {

  /** 列の中身がそのまま暗号文の列（起動のときに今の鍵の v2 に書き直す. plains に入れた列のほか）. */
  val columns: List[SecretRewrap.Column] = List(
    SecretRewrap.Column("user_integration", "secret", List("user_id", "kind")),
    SecretRewrap.Column("domain", "dkim_private"),
    SecretRewrap.Column("import_job", "secret"),
    SecretRewrap.Column("imap_sync", "secret"),
    SecretRewrap.Column("notify_target", "secret_enc"),
    // 保存したメッセージのデータの鍵（包み直すだけで、本文は書き直さない. skereru.storage.BlobKeys）
    SecretRewrap.Column("blob_key", "wrapped"),
    SecretRewrap.IntegrationToken
  )

  /** 前の版の平文の列（受信 Webhook の URL. 署名付きの Webhook の URL は鍵ではないので平文のまま）. */
  val plains: List[SecretRewrap.Plain] =
    List(SecretRewrap.Plain("notify_target", "url", "url_enc", where = Some("kind = 'chat_hook'")))

  /** 起動のときに裏で 1 回動かす: 平文の列を移し、前の形式・前の鍵の暗号文を今の鍵の v2 に書き直す. */
  def run(xa: Transactor[IO], lock: JobLock, box: SecretBox): IO[Unit] =
    SecretRewrap.run(xa, lock, box)(columns, plains)
}
