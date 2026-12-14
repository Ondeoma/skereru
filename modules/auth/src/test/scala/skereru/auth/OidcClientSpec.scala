package skereru.auth

import cats.effect.*
import io.circe.Json
import io.circe.parser.parse
import io.circe.syntax.*
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.client.Client

import java.nio.charset.StandardCharsets
import java.time.Instant
import java.util.Base64

/** 自前の OIDC クライアント: ID トークンからは要る項目だけを残し、ログアウトに id_token_hint を渡さない. */
class OidcClientSpec extends CatsEffectSuite {

  private val issuer = "https://idp.test"
  private val cfg = OidcConfig(issuer, "skereru", "secret", "https://mail.test/auth/callback")

  private def b64(s: String) =
    Base64.getUrlEncoder.withoutPadding.encodeToString(s.getBytes(StandardCharsets.UTF_8))

  private def idToken(nonce: String): String = {
    val claims = Json.obj(
      "iss" -> issuer.asJson,
      "aud" -> "skereru".asJson,
      "sub" -> "u-1".asJson,
      "exp" -> Instant.now().plusSeconds(300).getEpochSecond.asJson,
      "nonce" -> nonce.asJson,
      "email" -> "a@example.com".asJson,
      "email_verified" -> true.asJson,
      "name" -> "利用者".asJson,
      "sbirds_apps" -> Json.obj("stui" -> "チャット".asJson),
      "sbirds_app" -> "メール".asJson
    )
    s"${b64("""{"alg":"RS256"}""")}.${b64(claims.noSpaces)}.c2ln"
  }

  private def client(endSession: Boolean): IO[OidcClient] = {
    val discovery =
      Json.obj(
        "issuer" -> issuer.asJson,
        "authorization_endpoint" -> s"$issuer/authorize".asJson,
        "token_endpoint" -> s"$issuer/token".asJson
      ).deepMerge(if endSession then Json.obj("end_session_endpoint" -> s"$issuer/logout".asJson) else Json.obj())
    val app = HttpApp[IO] { req =>
      req.uri.path.renderString match {
        case "/.well-known/openid-configuration" => IO.pure(Response[IO]().withEntity(discovery))
        case "/token" => IO.pure(Response[IO]().withEntity(Json.obj("id_token" -> idToken("n-1").asJson)))
        case _ => IO.pure(Response[IO](Status.NotFound))
      }
    }
    OidcClient.create(cfg, Client.fromHttpApp(app))
  }

  test("セッションに持つのは iss・aud・sub とアプリの一覧だけ（ID トークン・メールアドレスは持たない）") {
    client(endSession = true).flatMap(_.authenticate("code", "verifier", "n-1", Instant.now())).map { id =>
      assertEquals(id.sub, "u-1")
      assert(id.emailVerified)
      val stored = id.sessionClaims.getOrElse(fail("sessionClaims がありません"))
      assert(stored.startsWith("{"), stored)
      val keys = parse(stored).toOption.flatMap(_.asObject).map(_.keys.toSet).getOrElse(Set.empty)
      assertEquals(keys, Set("iss", "aud", "sub", "sbirds_apps", "sbirds_app"))
      val names = sbirds.auth.AppNames.fromStored(stored)
      assertEquals(names.get("stui"), Some("チャット"))
      assertEquals(names.get(sbirds.auth.AppNames.SsoSubject), Some("u-1"))
    }
  }

  test("ログアウトの URL には id_token_hint を入れず、client_id で知らせる") {
    client(endSession = true).flatMap(_.logoutUri("https://mail.test/")).map { u =>
      val q = u.getOrElse(fail("ログアウトの URL がありません")).query.params
      assertEquals(q.get("client_id"), Some("skereru"))
      assertEquals(q.get("post_logout_redirect_uri"), Some("https://mail.test/"))
      assert(!q.contains("id_token_hint"))
    }
  }

  test("end_session_endpoint が無ければログアウトの URL は無い") {
    client(endSession = false).flatMap(_.logoutUri("https://mail.test/")).map(u => assertEquals(u, None))
  }
}
