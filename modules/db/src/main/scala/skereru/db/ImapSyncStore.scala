package skereru.db

import sbirds.db.*

import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import skereru.shared.*

import java.util.UUID

/** IMAP の同期で、引き受けたノードが使う行（接続情報は暗号化したまま）. */
final case class ImapSyncJob(id: UUID, userId: UUID, secret: String)

/** 同期で見た取り込み元のメール（フォルダ・UIDVALIDITY・UID）. */
final case class SeenKey(folder: String, uidvalidity: Long, uid: Long)

/** IMAP の定期的な同期（imap_sync）と、同期で見たメール（imap_sync_seen）. */
final class ImapSyncStore(xa: Transactor[IO]) extends TxStore(xa) {

  private val cols =
    fr"id, source, interval_minutes, enabled, last_run_at, last_imported, last_error, next_run_at, created_at"

  /** 作る（1人 ImapSync.MaxPerUser 件まで. 超えていれば None）. id は、secret の暗号化の文脈に使ったものを渡す. */
  def create(id: UUID, userId: UUID, source: String, secret: String, intervalMinutes: Int): IO[Option[ImapSyncDto]] =
    tx(
      // 同時に作っても上限を超えないよう、その人の行を押さえてから数える
      (sql"select 1 from app_user where id = $userId for update".query[Int].option *>
        sql"select count(*) from imap_sync where user_id = $userId".query[Int].unique).flatMap { n =>
        if n >= ImapSync.MaxPerUser then FC.pure(None)
        else
          (fr"""insert into imap_sync (id, user_id, source, secret, interval_minutes)
                values ($id, $userId, $source, $secret, $intervalMinutes) returning""" ++ cols)
            .query[ImapSyncDto].unique.map(Some(_))
      }
    )

  def list(userId: UUID): IO[List[ImapSyncDto]] =
    tx(
      (fr"select" ++ cols ++ fr"from imap_sync where user_id = $userId order by created_at").query[ImapSyncDto].to[List]
    )

  def find(userId: UUID, id: UUID): IO[Option[ImapSyncDto]] =
    tx((fr"select" ++ cols ++ fr"from imap_sync where user_id = $userId and id = $id").query[ImapSyncDto].option)

  /**
   * 変える（入れたものだけ）. 有効にし直したとき・接続情報を入れ直したときは、失敗の回数を数え直して、すぐに同期する.
   * 間隔を変えたときは、次の同期を「最後の同期 + 新しい間隔」にする.
   */
  def update(userId: UUID,
             id: UUID,
             intervalMinutes: Option[Int],
             enabled: Option[Boolean],
             secret: Option[String]): IO[Option[ImapSyncDto]] = {
    val restart = enabled.contains(true) || secret.isDefined
    tx((fr"""update imap_sync set
               interval_minutes = coalesce($intervalMinutes, interval_minutes),
               enabled = coalesce($enabled, enabled),
               secret = coalesce($secret, secret),
               failures = case when $restart then 0 else failures end,
               last_error = case when $restart then null else last_error end,
               next_run_at = case
                 when $restart then now()
                 when ${intervalMinutes.isDefined} then
                   coalesce(last_run_at, now()) + make_interval(mins => coalesce($intervalMinutes, interval_minutes))
                 else next_run_at end
             where user_id = $userId and id = $id returning""" ++ cols).query[ImapSyncDto].option)
  }

  /** 暗号化した接続情報（パスワードを入れ直すときに、ほかの値を引き継ぐ）. */
  def secret(userId: UUID, id: UUID): IO[Option[String]] =
    tx(sql"select secret from imap_sync where user_id = $userId and id = $id".query[String].option)

  def delete(userId: UUID, id: UUID): IO[Int] =
    tx(sql"delete from imap_sync where user_id = $userId and id = $id".update.run)

  /** すぐに同期する（次の定期処理で動く）. */
  def runNow(userId: UUID, id: UUID): IO[Int] =
    tx(sql"update imap_sync set next_run_at = now() where user_id = $userId and id = $id and enabled".update.run)

  /**
   * 時刻が来た同期を1つ引き受ける（lease の間はほかのノードに渡さない）. 引き受けたノードが止まった（lease が切れた）ものも引き継ぐ.
   * 使えない利用者（無効・IdP で止めた）のものは動かさない（また使えるようになれば続きから動く）.
   */
  def claim(node: String, leaseMinutes: Int = 15): IO[Option[ImapSyncJob]] = tx(
    (fr"""update imap_sync set node = $node, lease_until = now() + make_interval(mins => $leaseMinutes)
          where id = (select i.id from imap_sync i join app_user u on u.id = i.user_id
                      where i.enabled and i.next_run_at <= now() and (i.lease_until is null or i.lease_until < now())
                        and""" ++ UserStore.usable ++ fr"""
                      order by i.next_run_at limit 1 for update of i skip locked)
          returning id, user_id, secret""").query[ImapSyncJob].option
  )

  /** 長く掛かっているとき、lease を延ばす. */
  def extend(id: UUID, node: String, leaseMinutes: Int = 15): IO[Unit] = tx(
    sql"""update imap_sync set lease_until = now() + make_interval(mins => $leaseMinutes)
          where id = $id and node = $node""".update.run.void
  )

  /**
   * 1回の同期を終える. 次の同期は今から間隔の後. 失敗が ImapSync.MaxFailures 回続いたら止める（enabled = false）.
   * 失敗が続いて止めたら true を返す.
   */
  def finish(id: UUID, imported: Int, error: Option[String]): IO[Boolean] = tx(
    sql"""update imap_sync set
             node = null, lease_until = null, last_run_at = now(),
             last_imported = $imported, last_error = ${error.map(_.take(1000))},
             failures = case when ${error.isDefined} then failures + 1 else 0 end,
             enabled = enabled and not (${error.isDefined} and failures + 1 >= ${ImapSync.MaxFailures}),
             next_run_at = now() + make_interval(mins => interval_minutes)
           where id = $id returning (not enabled and failures >= ${ImapSync.MaxFailures})""".query[Boolean].option.map(
      _.getOrElse(false)
    )
  )

  // ---------------------------------------------------------------- 同期で見たメール

  /** keys のうち、すでに見たもの. */
  def seen(syncId: UUID, folder: String, uidvalidity: Long, uids: List[Long]): IO[Set[Long]] =
    if uids.isEmpty then IO.pure(Set.empty)
    else
      tx(sql"""select uid from imap_sync_seen
               where sync_id = $syncId and folder = $folder and uidvalidity = $uidvalidity and uid = any($uids)"""
        .query[Long].to[Set])

  def markSeen(syncId: UUID, keys: List[SeenKey]): IO[Unit] =
    if keys.isEmpty then IO.unit
    else
      tx(Update[(UUID, String, Long, Long)](
        """insert into imap_sync_seen (sync_id, folder, uidvalidity, uid) values (?, ?, ?, ?)
           on conflict do nothing"""
      ).updateMany(keys.map(k => (syncId, k.folder, k.uidvalidity, k.uid))).void)

  /** 同期の範囲より十分古い「見た」記録を消す. */
  def purgeSeen(days: Int = 7): IO[Int] =
    tx(sql"delete from imap_sync_seen where seen_at < now() - make_interval(days => $days)".update.run)
}
