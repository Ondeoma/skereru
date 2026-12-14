package skereru.api

import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import skereru.db.{Learning, QueueStore}
import skereru.shared.*

import java.util.UUID

/** ベイズの学習: 同じメールを二度数えないこと、判定の付け替え、自動で学習するメールの選び方. */
class BayesLearnSpec extends ApiTestEnv {

  withEnv("同じメールは二度数えず、逆の判定に付け替えると前の学習を取り消す") { e =>
    val q = new QueueStore(e.xa)
    val tag = UUID.randomUUID().toString.take(8)
    val blob = s"bayes-$tag"
    val toks = Set(s"tok-$tag")
    def counts(u: UUID) =
      sql"select spam, ham from bayes_token where user_id = $u and token = ${toks.head}".query[(Int, Int)].option
        .transact(e.xa)
    for {
      uid <- user(e, tag)
      a <- q.train(uid, blob, toks, spam = true)
      b <- q.train(uid, blob, toks, spam = true)
      afterSpam <- counts(uid)
      c <- q.train(uid, blob, toks, spam = false)
      afterHam <- counts(uid)
      global <- counts(Learning.Global)
    } yield {
      assert(a); assert(!b); assert(c)
      assertEquals(afterSpam, Some((1, 0)))
      assertEquals(afterHam, Some((0, 1)))
      assertEquals(global, Some((0, 1)))
    }
  }

  withEnv("自動で学習するのは、迷惑メールに置かれたままのものと、受信トレイで読んだ点数の低いものだけ") { e =>
    val q = new QueueStore(e.xa)
    val tag = UUID.randomUUID().toString.take(8)
    for {
      uid <- user(e, tag)
      _ <- new skereru.db.MailStore(e.xa).ensureDefaults(uid)
      boxes <- sql"select special_use, id from mailbox where user_id = $uid and special_use is not null"
        .query[(String, UUID)].to[List].transact(e.xa).map(_.toMap)
      junk = boxes(SpecialUse.Junk); inbox = boxes(SpecialUse.Inbox); sent = boxes(SpecialUse.Sent)
      // 利用者が作ったメールボックス（special_use が null）
      mine <-
        sql"insert into mailbox (id, user_id, name, uidvalidity) values (${UUID.randomUUID()}, $uid, ${"自分の-" + tag}, 1) returning id"
          .query[UUID].unique.transact(e.xa)
      // (名前, メールボックス, 何日前, 既読, 点数)
      _ <- List(
        ("spam-old", junk, 3, false, Some(9.0)),
        ("spam-new", junk, 0, false, Some(9.0)),
        ("ham-old", inbox, 10, true, Some(0.5)),
        ("ham-unread", inbox, 10, false, Some(0.5)),
        ("ham-new", inbox, 2, true, Some(0.5)),
        ("ham-high", inbox, 10, true, Some(6.0)),
        ("ham-noscore", inbox, 10, true, None),
        ("sent-old", sent, 10, true, Some(0.0)),
        ("own-old", mine, 10, true, Some(0.5)),
        ("both", inbox, 10, true, Some(0.5)),
        ("both", junk, 3, false, Some(9.0))
      ).zipWithIndex.traverse_ { case ((name, box, days, seen, score), i) =>
        message(e, uid, box, s"$name-$tag", i + 1L, days, seen, score, newBlob = !(name == "both" && box == junk))
      }
      first <- q.learnCandidates(spamDays = 1, hamDays = 7, junkScore = 5.0, limit = 100000)
      found = first.filter(_._1 == uid).map(c => c._2.stripSuffix(s"-$tag") -> c._3).toMap
      _ <- q.train(uid, s"ham-old-$tag", Set(s"t-$tag"), spam = false)
      second <- q.learnCandidates(spamDays = 1, hamDays = 7, junkScore = 5.0, limit = 100000)
    } yield {
      assertEquals(found, Map("spam-old" -> true, "ham-old" -> false, "own-old" -> false))
      assertEquals(second.filter(_._1 == uid).map(_._2).toSet, Set(s"spam-old-$tag", s"own-old-$tag"))
    }
  }

  private def user(e: Env, tag: String) = for {
    who <- devLogin(e, s"bayes-$tag", admin = false)
    me <- call(e, who, org.http4s.Method.GET, "/api/me").map(_._2)
  } yield UUID.fromString(me.hcursor.get[String]("id").toOption.get)

  private def message(e: Env,
                      uid: UUID,
                      box: UUID,
                      blob: String,
                      n: Long,
                      daysAgo: Int,
                      seen: Boolean,
                      score: Option[Double],
                      newBlob: Boolean) = {
    val flags = if seen then List(Flag.Seen) else Nil
    (sql"insert into blob (id, size, data) values ($blob, 1, ${Array[Byte](1)})".update.run.whenA(newBlob) *>
      sql"""insert into message (id, user_id, mailbox_id, uid, modseq, blob_id, size, internal_date, flags, thread_id, spam_score)
            values (${UUID.randomUUID()}, $uid, $box, ${1000 + n}, 1, $blob, 1, now() - make_interval(days => $daysAgo),
                    $flags, ${UUID.randomUUID()}, ${score.map(_.toFloat)})""".update.run).transact(e.xa).void
  }
}
