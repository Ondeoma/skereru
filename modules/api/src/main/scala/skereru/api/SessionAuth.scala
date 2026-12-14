package skereru.api

import cats.effect.*
import org.http4s.*
import org.typelevel.ci.CIString
import sbirds.auth.Crypto
import sbirds.http.{SessionAuthBase, SessionCookie}
import skereru.auth.ApiKeys
import skereru.db.*

import java.time.Instant

/** 認証: Cookie のセッション、または `Authorization: Bearer <APIキー>`。 */
final class SessionAuth(users: UserStore, cfg: ApiConfig)
  extends SessionAuthBase[AuthSession](
    new SessionCookie(cfg.cookieName, cfg.cookieSecure, cfg.sessionTtl),
    ApiKeys.looksLike
  ) {

  private def isAdmin(u: User, gs: List[String]) = u.isAdmin || gs.exists(cfg.adminGroups.contains)

  /**
   * APIキーでは、グループによる管理者の権限は、最近ログインして（グループを同期して）いるときだけ認める。
   * IdP で管理者のグループから外しても、ログインしない限りこちらのグループは古いままなので。
   */
  private def isAdminForKey(u: User, gs: List[String], now: Instant) =
    u.isAdmin ||
      (gs.exists(cfg.adminGroups.contains) &&
        u.lastLoginAt.exists(_.isAfter(now.minusSeconds(cfg.adminGroupFreshness.toSeconds))))

  protected def findKey(hash: Array[Byte], req: Request[IO], now: Instant): IO[Option[AuthSession]] =
    users.findApiKey(hash, now).map(_.map { (u, gs, kid, scopes) =>
      val mcp = SessionAuthBase.mcp(req, "X-Skereru-Mcp")
      AuthSession(u, gs, isAdminForKey(u, gs, now), AuthVia.ApiKey(kid, scopes.toSet, mcp))
    })

  protected def findSession(hash: Array[Byte], now: Instant): IO[Option[AuthSession]] =
    users.findSession(hash, now).map(_.map((u, gs) => AuthSession(u, gs, isAdmin(u, gs))))

  protected def sessionClaims(hash: Array[Byte]): IO[Option[String]] = users.sessionClaims(hash)

  protected def deleteSession(hash: Array[Byte]): IO[Unit] = users.deleteSession(hash)

  /**
   * セッションを発行する。管理者のセッションは短くする（IdP での権限の取り消しを早く反映するため）。
   * claims は OIDC でログインしたときの Identity.sessionClaims（アプリの一覧・アカウントの確かめに要る項目だけ）。
   */
  def issue(user: User, req: Request[IO], claims: Option[String] = None): IO[ResponseCookie] = {
    val token = Crypto.randomToken()
    users.groupsIO(user.id).flatMap { gs =>
      val ttl = if isAdmin(user, gs) then cfg.adminSessionTtl else cfg.sessionTtl
      users.createSession(
        Crypto.sha256(token),
        user.id,
        Instant.now().plusSeconds(ttl.toSeconds),
        Some(ReqInfo.clientIp(req)),
        req.headers.get(CIString("User-Agent")).map(_.head.value),
        claims
      ).as(cookie.cookie(token, ttl.toSeconds))
    }
  }
}
