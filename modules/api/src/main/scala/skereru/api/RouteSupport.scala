package skereru.api

import cats.effect.*
import io.circe.Json
import org.http4s.*
import sbirds.http.{Csrf, RouteHelpers}
import skereru.core.ErrorCode
import skereru.db.*
import skereru.shared.*

/**
 * *Routes に共通の補助（エラー応答・認証・スコープ・CSRF）。本文・クエリ・パスの UUID・302 は sbirds.http.RouteHelpers。
 */
trait RouteSupport extends RouteHelpers {
  protected def sessions: SessionAuth

  protected def bodyInvalid: sbirds.shared.ErrorCode = ErrorCode.RequestBodyInvalid

  override protected def uploadCodes: sbirds.http.TempUpload.Codes =
    sbirds.http.TempUpload.Codes(ErrorCode.UploadNotMultipart, ErrorCode.UploadFileMissing, ErrorCode.UploadTooLarge)

  /** 0 以上 max 以下の整数のパラメータ（offset にも使うので、下限は RouteHelpers の 1 でなく 0）。 */
  override protected def intParam(req: Request[IO], k: String, default: Int, max: Int): Int =
    param(req, k).flatMap(_.toIntOption).map(v => math.max(0, math.min(v, max))).getOrElse(default)

  private val safe = Set(Method.GET, Method.HEAD, Method.OPTIONS)

  /** 画面が付ける専用のヘッダー（X-Skereru）があるかを確かめる（オリジンは照合しない）。ログアウトでも使う。 */
  protected val csrf: Csrf.Policy = Csrf.Policy.headerOnly("X-Skereru")

  /**
   * ログインしていなければ 401。スコープが足りなければ 403。
   * Cookie で更新系の要求をするときは X-Skereru ヘッダーを必須にする（ほかのサイトからは付けられないので CSRF を防げる）。
   */
  protected def authed(req: Request[IO], scope: String = "")(f: AuthSession => IO[Response[IO]]): IO[Response[IO]] =
    sessions.fromRequest(req).flatMap {
      case None => err(ErrorCode.NotLoggedIn)
      case Some(s) =>
        val need = if scope.nonEmpty then scope else if safe.contains(req.method) then ApiScope.Read else ApiScope.Write
        // 操作したユーザーを、トレース（スパンの属性）とこの中のログに載せる
        withUser(s.user.id, s.user.name) {
          if s.isSession && Csrf.foreign(req, csrf) then err(ErrorCode.CsrfHeaderMissing)
          else if !s.can(need) then
            if need == ApiScope.Admin then err(ErrorCode.AdminOnly)
            else err(ErrorCode.ApiKeyScopeMissing, s"このAPIキーには $need のスコープがありません")
          else f(s)
        }
    }

  protected def admin(req: Request[IO])(f: AuthSession => IO[Response[IO]]): IO[Response[IO]] =
    authed(req, ApiScope.Admin)(f)

  /** Cookie のセッションのみ（APIキー・アプリパスワードの発行など）。 */
  protected def sessionOnly(req: Request[IO])(f: AuthSession => IO[Response[IO]]): IO[Response[IO]] =
    authed(req)(onlySession(f))

  /** 管理者の、Cookie のセッションのみ（APIキーでエージェント専用アカウントを管理させない）。 */
  protected def adminSessionOnly(req: Request[IO])(f: AuthSession => IO[Response[IO]]): IO[Response[IO]] =
    admin(req)(onlySession(f))

  private def onlySession(f: AuthSession => IO[Response[IO]])(s: AuthSession): IO[Response[IO]] =
    if s.isSession then f(s) else err(ErrorCode.SessionOnly)

  protected def audit(users: UserStore,
                      s: AuthSession,
                      req: Request[IO],
                      action: String,
                      target: Option[String],
                      detail: Json = Json.obj()): IO[Unit] =
    users.audit(Some(s.user.id), s.viaString, action, target, Some(ReqInfo.clientIp(req)), detail)
}
