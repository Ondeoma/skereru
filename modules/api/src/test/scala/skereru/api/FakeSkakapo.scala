package skereru.api

import cats.effect.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.dsl.io.*
import org.http4s.headers.Authorization

/**
 * 試験用の skakapo（文章の下書き）. トークン "skakapo-token" だけを受け付ける. 受けた本文は requests に貯める.
 * 要点が「残高なし」なら、クレジットを使い切ったとして 402 を返す.
 */
final class FakeSkakapo {
  val requests = new java.util.concurrent.ConcurrentLinkedQueue[Json]()

  val app: HttpApp[IO] = HttpRoutes.of[IO] {
    case req if !req.headers.get[Authorization].exists(_.credentials.renderString == "Bearer skakapo-token") =>
      IO.pure(Response[IO](Status.Unauthorized))
    case req @ POST -> Root / "api" / "compose" / "draft" =>
      req.as[Json].flatMap { j =>
        IO(requests.add(j)) *> {
          if j.hcursor.get[String]("instruction").contains("残高なし") then IO.pure(Response[IO](Status.PaymentRequired))
          else Ok(Json.obj("text" -> "承知しました。\n来週火曜の午後で調整します。".asJson, "model" -> "m".asJson, "costUsd" -> 0.01.asJson))
        }
      }
    case _ => NotFound()
  }.orNotFound
}

object FakeSkakapo {
  val Url = "https://skakapo.test"
}
