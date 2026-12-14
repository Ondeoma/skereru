package skereru.mail

import cats.effect.*
import cats.syntax.all.*
import skereru.core.*
import skereru.db.QueueStore

/**
 * ベイズの自動の学習. 利用者が「迷惑メール」に移すのを待たず、置かれたままのメールから学ぶ（全員の共有の学習を、利用者の設定によらず効かせる）。
 *  - 迷惑メールに spamDays 日より長く置かれ、戻されなかったもの → spam
 *  - 受信トレイ・アーカイブなどに hamDays 日より長く置かれた既読のもので、迷惑メールの点に届かなかったもの → ham
 * 学習したメールは bayes_learned に残るので、同じメールを二度は数えない（初めの 1 回は、溜まっているメールを batch 通ずつ学ぶ）.
 */
final class BayesAutoLearn(queue: QueueStore,
                           blobs: skereru.storage.Blobs,
                           junkScore: Double,
                           log: String => Unit,
                           spamDays: Int = 1,
                           hamDays: Int = 7,
                           batch: Int = 500) {

  /** 1 回ぶん学ぶ. 学んだ通数（spam・ham）を返す. */
  def run: IO[(Int, Int)] =
    queue.learnCandidates(spamDays, hamDays, junkScore, batch).flatMap(_.traverse { (user, blobId, spam) =>
      blobs.get(blobId).flatMap {
        case None => IO.pure(None)
        case Some(raw) => queue.train(user, blobId, Bayes.tokens(raw, Mime.parse(raw)), spam).map(Option.when(_)(spam))
      }
    }).flatTap { r =>
      val (s, h) = (r.count(_.contains(true)), r.count(_.contains(false)))
      IO.whenA(s + h > 0)(IO(log(s"[bayes] 自動の学習: spam $s 通・ham $h 通")))
    }.map(r => (r.count(_.contains(true)), r.count(_.contains(false))))
}
