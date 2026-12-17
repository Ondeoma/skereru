package skereru.api

import cats.effect.*
import org.http4s.*
import org.typelevel.ci.CIString
import sbirds.auth.{Crypto, McpAccessTokens, McpGrant}
import sbirds.http.{SessionAuthBase, SessionCookie}
import skereru.auth.ApiKeys
import skereru.db.*
import skereru.shared.ApiScope

import java.nio.charset.StandardCharsets
import java.time.Instant
import java.util.UUID

/**
 * 認証: Cookie のセッション、`Authorization: Bearer <APIキー>`、または sruru が MCP 用に出したアクセストークン（JWT）。
 * mcpTokens を渡すと、Claude Code などが OAuth で受け取ったトークンで MCP（とツールが呼ぶ REST）を使える。
 */
final class SessionAuth(users: UserStore, cfg: ApiConfig, mcp: Option[McpAccessTokens] = None)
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

  override protected def mcpTokens: Option[McpAccessTokens] = mcp

  /**
   * MCP のアクセストークンの持ち主: sub の利用者（一度 skereru にログインした人. 無効・IdP で止めた・エージェント専用アカウントは除く）。
   * APIキーと同じ扱い（MCP 経由・スコープは read〈:write があれば write も〉. send・admin は付けない）。
   * 管理者かは APIキーと同じく、グループによるものは最近ログインしているときだけ認める。
   * キーの ID はクライアントごとに決まった値（クライアントの ID から作る）。
   */
  override protected def findOAuth(g: McpGrant, req: Request[IO]): IO[Option[AuthSession]] =
    users.usableBySub(g.sub).map(_.map { (u, gs) =>
      val scopes = Set(ApiScope.Read) ++ Option.when(g.canWrite)(ApiScope.Write)
      val kid = UUID.nameUUIDFromBytes(("oauth:" + g.clientId).getBytes(StandardCharsets.UTF_8))
      AuthSession(u, gs, isAdminForKey(u, gs, Instant.now()), AuthVia.ApiKey(kid, scopes, mcp = true))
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
