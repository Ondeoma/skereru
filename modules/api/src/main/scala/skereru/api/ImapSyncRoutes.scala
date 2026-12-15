package skereru.api

import java.util.UUID

import skereru.core.ErrorCode

import cats.effect.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import skereru.db.ImapSyncStore
import skereru.mail.ImapSyncer
import skereru.shared.*

/**
 * IMAP の定期的な同期（ほかのメールサービスの直近のメールを、決めた間隔で取り込む）.
 * ほかのサービスのパスワードを預かるので、取り込みと同じく、画面（Cookie のセッション）からだけ受け付ける.
 */
final class ImapSyncRoutes(syncer: ImapSyncer, store: ImapSyncStore, val sessions: SessionAuth) extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "imap-syncs" => getSyncs(req)
    case req @ POST -> Root / "api" / "imap-syncs" => postSync(req)
    case req @ PUT -> Root / "api" / "imap-syncs" / UuidVar(id) => putSync(req, id)
    case req @ DELETE -> Root / "api" / "imap-syncs" / UuidVar(id) => deleteSync(req, id)
    case req @ POST -> Root / "api" / "imap-syncs" / UuidVar(id) / "run" => postRun(req, id)
  }

  private def getSyncs(req: Request[IO]): IO[Response[IO]] =
    sessionOnly(req)(s => store.list(s.user.id).flatMap(Ok(_)))

  private def postSync(req: Request[IO]): IO[Response[IO]] =
    sessionOnly(req)(s =>
      body[ImapSyncReq](req)(r =>
        syncer.create(s.user.id, r).flatMap {
          case Right(d) => Created(d)
          case Left((code, m)) => err(code, m)
        }
      )
    )

  private def putSync(req: Request[IO], id: UUID): IO[Response[IO]] =
    sessionOnly(req)(s =>
      body[ImapSyncUpdateReq](req)(r =>
        syncer.update(s.user.id, id, r).flatMap {
          case Right(d) => Ok(d)
          case Left((code, m)) => err(code, m)
        }
      )
    )

  private def deleteSync(req: Request[IO], id: UUID): IO[Response[IO]] =
    sessionOnly(req)(s =>
      store.delete(s.user.id, id).flatMap(n => if n > 0 then NoContent() else err(ErrorCode.ImapSyncNotFound))
    )

  private def postRun(req: Request[IO], id: UUID): IO[Response[IO]] =
    sessionOnly(req)(s =>
      store.runNow(s.user.id, id).flatMap(n => if n > 0 then Ok(UpdatedDto(n)) else err(ErrorCode.ImapSyncNotFound))
    )
}
