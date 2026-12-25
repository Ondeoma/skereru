package skereru.api

import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import sbirds.auth.{IdpProfile, UserEventHandler}
import skereru.db.UserStore

/**
 * IdP（sruru）で使えなくなった・戻った・値が変わった利用者の処理（`/auth/user-events` の知らせと、1 日 1 回の照らし合わせから呼ばれる）.
 * 止める: 印（idp_revoked_at）を付け、画面のセッションを消す. アプリパスワード（IMAP・POP3・SMTP）・APIキー・
 * OAuth の連携のトークン・MCP は消さず、使うたびに印を見て断る. つないだままの IMAP・SMTP・変更の通知（SSE）も、確かめ直して切る.
 * 届いたメールは受け取り続ける（Delivery. 転送・自動返信・通知はしない）.
 * 戻す: 印だけを外す（管理者が付けた disabled は変えない）. 何度呼ばれても同じ結果になる. 知らない sub は何もしない.
 * 監査ログは、状態が変わったときだけ残す.
 * 値が変わった: 名前・メールアドレス・アイコンの URL を、ログインを待たずに合わせる.
 * trustEmail は email_verified がない IdP のメールアドレスを確かめ済みとして扱うか（OIDC_TRUST_EMAIL）。
 */
final class IdpUserEvents(users: UserStore, trustEmail: Boolean = false) extends UserEventHandler {

  def revoked(sub: String, reason: String): IO[Unit] =
    users.idpRevoke(sub, reason).flatMap(_.filter(_.newly).traverse_(r =>
      users.audit(Some(r.id), "idp", "user.idp_revoked", Some(r.id.toString), None, Json.obj("reason" -> reason.asJson))
    ))

  def restored(sub: String): IO[Unit] =
    users.idpRestore(sub).flatMap(_.traverse_(id =>
      users.audit(Some(id), "idp", "user.idp_restored", Some(id.toString), None)
    ))

  /** 確かめられていないメールアドレスは、ログイン（Oidc.verifiedEmail）と同じく使わない。 */
  override def updated(sub: String, claims: Json): IO[Unit] = {
    val p = IdpProfile.of(claims)
    users.updateFromIdp(sub, p, trustedEmail = p.emailVerified.getOrElse(trustEmail))
  }
}
