package skereru.api

import cats.effect.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import skereru.core.ErrorCode
import skereru.db.UserStore
import skereru.storage.BlobRotation

/**
 * 保存したメールの鍵の入れ替え（全メールの暗号化し直し. 管理者だけ. 監査ログに残す）.
 * 鍵が DB と一緒に漏れたときは、APP_SECRET を入れ替えてから rekeyIds を付けて頼む.
 */
final class BlobKeyRoutes(rotation: BlobRotation, enabled: Boolean, users: UserStore, val sessions: SessionAuth)
  extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "admin" / "blob-keys" => getBlobKeys(req)
    case req @ POST -> Root / "api" / "admin" / "blob-keys" / "rotate" => postBlobKeysRotate(req)
  }

  /** 進み具合（頼んだことが無ければ requested が false）. */
  private def getBlobKeys(req: Request[IO]): IO[Response[IO]] =
    admin(req)(_ =>
      rotation.status.flatMap {
        case None => Ok(Json.obj("requested" -> false.asJson))
        case Some(s) =>
          Ok(Json.obj(
            "requested" -> true.asJson,
            "rekeyIds" -> s.rekeyIds.asJson,
            "requestedAt" -> s.requestedAt.toString.asJson,
            "finishedAt" -> s.finishedAt.map(_.toString).asJson,
            "done" -> s.done.asJson,
            "failed" -> s.failed.asJson,
            "remaining" -> s.remaining.asJson
          ))
      }
    )

  /** 新しい鍵を作って、裏で全メールを暗号化し直す. 本文 {"rekeyIds": true} で ID の鍵も新しくする. */
  private def postBlobKeysRotate(req: Request[IO]): IO[Response[IO]] =
    admin(req)(s =>
      if !enabled then err(ErrorCode.BlobRotationUnencrypted)
      else
        req.attemptAs[Json].value.flatMap { j =>
          val rekey = j.toOption.flatMap(_.hcursor.get[Boolean]("rekeyIds").toOption).getOrElse(false)
          rotation.request(rekey) *>
            audit(users, s, req, "blob.rotate_keys", None, Json.obj("rekeyIds" -> rekey.asJson)) *>
            Accepted(Json.obj("rekeyIds" -> rekey.asJson))
        }
    )
}
