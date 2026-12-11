package skereru.api

import cats.effect.*
import org.http4s.*
import skereru.core.ErrorCode
import skereru.shared.*

/**
 * skakapo（AI のエージェント）との連携: 要点から、メールの本文の下書きを作る.
 * 連携の手続き（connect・callback）は LinkRoutes. svc が None なら、このサーバーでは skakapo と連携できない.
 */
final class SkakapoRoutes(svc: Option[DraftAssistService], val sessions: SessionAuth) extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ POST -> Root / "api" / "integrations" / "skakapo" / "draft" => postDraft(req)
  }

  /** 下書きを作る（skakapo の費用が掛かるので write）. */
  private def postDraft(req: Request[IO]): IO[Response[IO]] =
    authed(req, ApiScope.Write)(s =>
      svc.fold(err(ErrorCode.SkakapoNotConfigured))(k => body[DraftAssistReq](req)(r => okJson(k.draft(s.user, r))))
    )
}
