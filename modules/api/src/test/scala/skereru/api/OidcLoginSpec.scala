package skereru.api

import cats.effect.*
import io.circe.Json
import io.circe.parser.parse
import io.circe.syntax.*
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.client.Client
import sbirds.auth.OidcClient
import sbirds.devidp.FakeIdp
import skereru.auth.Oidc

import java.time.Instant

/**
 * OIDC のログイン（sbirds-lib の OidcClient と skereru の Oidc.verifiedEmail）:
 * ID トークンからは要る項目だけを残し、確かめたメールアドレスだけを結び付けに使い、ログアウトに id_token_hint を渡さない.
 */
class OidcLoginSpec extends CatsEffectSuite {

  private val idp = FakeIdp

  private def idToken(nonce: String, verified: Option[Json]): String = {
    val claims = Json.obj(
      "iss" -> idp.issuer.asJson,
      "aud" -> idp.clientId.asJson,
      "sub" -> "u-1".asJson,
      "exp" -> Instant.now().plusSeconds(300).getEpochSecond.asJson,
      "nonce" -> nonce.asJson,
      "email" -> "a@example.com".asJson,
      "name" -> "利用者".asJson,
      "sbirds_apps" -> Json.obj("stui" -> "チャット".asJson),
      "sbirds_app" -> "メール".asJson
    ).deepMerge(verified.fold(Json.obj())(v => Json.obj("email_verified" -> v)))
    idp.sign(claims, typ = "JWT")
  }

  /** 発見の文書・JWKS は FakeIdp、トークンの入口は verified の email_verified を載せた ID トークンを返す. */
  private def client(verified: Option[Json] = Some(true.asJson), endSession: Boolean = true): IO[OidcClient] = {
    val base = idp.app()
    val discovery = idp.discovery.deepMerge(
      if endSession then Json.obj("end_session_endpoint" -> s"${idp.issuer}/logout".asJson) else Json.obj()
    )
    val app = HttpApp[IO] { req =>
      req.uri.path.renderString match {
        case "/.well-known/openid-configuration" => IO.pure(Response[IO]().withEntity(discovery))
        case "/token" => IO.pure(Response[IO]().withEntity(Json.obj("id_token" -> idToken("n-1", verified).asJson)))
        case _ => base.run(req)
      }
    }
    OidcClient.create(idp.config, Client.fromHttpApp(app))
  }

  private def login(c: OidcClient) = c.authenticate("code", "verifier", "n-1", Instant.now())

  test("セッションに持つのは iss・aud・sub とアプリの一覧だけ（ID トークン・メールアドレスは持たない）") {
    client().flatMap(login).map { r =>
      assertEquals(r.identity.sub, "u-1")
      val stored = r.sessionClaims
      assert(stored.startsWith("{"), stored)
      val keys = parse(stored).toOption.flatMap(_.asObject).map(_.keys.toSet).getOrElse(Set.empty)
      assertEquals(keys, Set("iss", "aud", "sub", "sbirds_apps", "sbirds_app"))
      val names = sbirds.auth.AppNames.fromStored(stored)
      assertEquals(names.get("stui"), Some("チャット"))
      assertEquals(names.get(sbirds.auth.AppNames.SsoSubject), Some("u-1"))
    }
  }

  test("結び付けに使うメールアドレス: email_verified があればそれに従い、なければ OIDC_TRUST_EMAIL に従う") {
    for {
      yes <- client(Some(true.asJson)).flatMap(login)
      str <- client(Some("TRUE".asJson)).flatMap(login)
      no <- client(Some(false.asJson)).flatMap(login)
      none <- client(None).flatMap(login)
    } yield {
      assertEquals(Oidc.verifiedEmail(yes.identity, trustEmail = false), Some("a@example.com"))
      assertEquals(Oidc.verifiedEmail(str.identity, trustEmail = false), Some("a@example.com"))
      assertEquals(Oidc.verifiedEmail(no.identity, trustEmail = true), None)
      assertEquals(Oidc.verifiedEmail(none.identity, trustEmail = false), None)
      assertEquals(Oidc.verifiedEmail(none.identity, trustEmail = true), Some("a@example.com"))
    }
  }

  test("署名が合わない ID トークンは受け付けない") {
    val forged = idp.sign(Json.obj("iss" -> idp.issuer.asJson), typ = "JWT", forged = true)
    val app = HttpApp[IO] { req =>
      if req.uri.path.renderString == "/token" then
        IO.pure(Response[IO]().withEntity(Json.obj("id_token" -> forged.asJson)))
      else idp.app().run(req)
    }
    OidcClient.create(idp.config, Client.fromHttpApp(app)).flatMap(login).attempt.map(r => assert(r.isLeft, r.toString))
  }

  test("ログアウトの URL には id_token_hint を入れず、client_id で知らせる") {
    client().flatMap(_.logoutUri("https://mail.test/")).map { u =>
      val q = u.getOrElse(fail("ログアウトの URL がありません")).query.params
      assertEquals(q.get("client_id"), Some(idp.clientId))
      assertEquals(q.get("post_logout_redirect_uri"), Some("https://mail.test/"))
      assert(!q.contains("id_token_hint"))
    }
  }

  test("end_session_endpoint が無ければログアウトの URL は無い") {
    client(endSession = false).flatMap(_.logoutUri("https://mail.test/")).map(u => assertEquals(u, None))
  }
}
