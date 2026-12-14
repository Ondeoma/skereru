package skereru.api

import cats.effect.*
import cats.syntax.all.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import sbirds.links.{LinkClient, LinkSite}
import skereru.core.ErrorCode
import skereru.shared.*

import java.util.UUID

/**
 * 兄弟のサービス（stui・skawau・skakapo）との OAuth 連携（クライアントの側. 認可コード + PKCE）の手続き.
 * 相手の OAUTH_CLIENTS に skereru を登録する（redirectUri は {PUBLIC_URL}/api/integrations/{サービス}/callback）.
 * 連携の始まり（connect）・戻り（callback）・やめる（connection）は sbirds.links の LinkRoutes（Cookie のセッションだけで受ける）.
 * links は設定されたサービス（設定されていないサービスは、状態だけ「設定なし」で返す）.
 * lastError は、そのサービスの裏の処理の最後の失敗（skawau への自動の保存など）.
 */
final class LinkRoutes(links: Map[String, LinkClient],
                       publicUrl: String,
                       val sessions: SessionAuth,
                       lastError: (String, UUID) => IO[Option[String]] = (_, _) => IO.pure(None))
  extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "integrations" / p if LinkRoutes.Providers(p) => getIntegration(req, p)
  } <+> new sbirds.links.LinkRoutes(site, LinkRoutes.Providers).routes

  /** 連携の入口のうち skereru で決めること（戻り先は設定の「連携」だけ）. */
  private object site extends LinkSite {

    // 連携を始めた利用者の IdP の sub（相手に login_hint で渡し、トークンの持ち主と照らす）
    def subOf(uid: UUID): IO[Option[String]] =
      links.values.headOption.fold(IO.pure(Option.empty[String]))(_.store.subOf(
        uid,
        sbirds.db.AccountSql(sub = "oidc_sub")
      ))
    def publicUrl: String = LinkRoutes.this.publicUrl
    def link(p: String): Option[LinkClient] = links.get(p)
    def withUser(req: Request[IO])(f: UUID => IO[Response[IO]]): IO[Response[IO]] = sessionOnly(req)(s => f(s.user.id))
    def notConfigured(p: String): IO[Response[IO]] = err(ErrorCode.LinkNotConfigured)
    override def defaultBack: String = LinkRoutes.Back
    override def returnTo(req: Request[IO]): String = LinkRoutes.Back
    override def expiredResult: String = "expired"
  }

  private def getIntegration(req: Request[IO], p: String): IO[Response[IO]] =
    authed(req)(s =>
      (links.get(p).traverse(_.connected(s.user.id)), sessions.appNames(req), lastError(p, s.user.id)).flatMapN(
        (on, names, last) =>
          Ok(LinkStatusDto(
            links.contains(p),
            on.contains(true),
            links.get(p).map(_.cfg.url),
            names.getOrElse(p, p),
            last
          ))
      )
    )
}

object LinkRoutes {
  val Providers: Set[String] = Set("stui", "skawau", "skakapo")

  /** 連携の後に戻る画面（設定の「連携」）. */
  val Back = "/settings?tab=integrations"
}
