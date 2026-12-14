package skereru.api

import cats.effect.*
import doobie.implicits.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import sbirds.auth.{AppNames, Crypto}

import java.nio.charset.StandardCharsets
import java.time.Instant
import java.util.{Base64, UUID}

/** セッションに持つ SSO の項目（sso_claims）からアプリの一覧を読む. TEST_DATABASE_URL がなければ飛ばす（ApiTestEnv）. */
class SessionClaimsSpec extends ApiTestEnv {

  private val claims = Json.obj(
    "iss" -> "https://idp.test".asJson,
    "aud" -> "skereru".asJson,
    "sub" -> "u-1".asJson,
    "sbirds_apps" -> Json.obj("stui" -> "チャット".asJson),
    "sbirds_app" -> "メール".asJson
  )

  /** 開発用のログインの人の ID と、stored を持たせた新しいセッションの Cookie. */
  private def session(e: Env, stored: Option[String]): IO[(Who.Cookie, Array[Byte])] =
    for {
      c <- devLogin(e, s"Claims-${UUID.randomUUID().toString.take(8)}", admin = false)
      me <- call(e, c, Method.GET, "/api/me").map(_._2)
      uid = UUID.fromString(me.hcursor.get[String]("id").getOrElse(fail(me.noSpaces)))
      token = Crypto.randomToken()
      hash = Crypto.sha256(token)
      _ <- e.users.createSession(hash, uid, Instant.now().plusSeconds(600), None, None, stored)
    } yield (Who.Cookie(c.name, token), hash)

  private def appNames(e: Env, c: Who.Cookie): IO[Map[String, String]] =
    call(e, c, Method.GET, "/api/me").map(_._2.hcursor.get[Map[String, String]]("appNames").getOrElse(Map.empty))

  withEnv("セッションに持った項目から、アプリの一覧とアカウントの確かめの値を読む") { e =>
    session(e, Some(AppNames.claimsOf(s"e30.${b64(claims.noSpaces)}.c2ln"))).flatMap { (c, hash) =>
      for {
        stored <- e.users.sessionClaims(hash)
        _ = assert(stored.exists(_.startsWith("{")), stored.toString)
        names <- appNames(e, c)
      } yield {
        assertEquals(names.get("stui"), Some("チャット"))
        assertEquals(names.get(AppNames.SelfKey), Some("メール"))
        assertEquals(names.get(AppNames.SsoSubject), Some("u-1"))
      }
    }
  }

  withEnv("前の版が持った ID トークンそのものでも、アプリの一覧が読める") { e =>
    session(e, Some(s"e30.${b64(claims.noSpaces)}.c2ln")).flatMap((c, _) =>
      appNames(e, c).map(n => assertEquals(n.get("stui"), Some("チャット")))
    )
  }

  withEnv("ログアウトはセッションを消し、IdP が無ければ / へ戻す") { e =>
    session(e, Some(claims.noSpaces)).flatMap { (c, hash) =>
      for {
        out <- call(e, c, Method.POST, "/auth/logout")
        left <- sql"select count(*) from session where token_hash = $hash".query[Long].unique.transact(e.xa)
      } yield {
        assertEquals(out._1, Status.Ok, out._2.noSpaces)
        assertEquals(out._2.hcursor.get[String]("redirect").toOption, Some("/"))
        assertEquals(left, 0L)
      }
    }
  }

  private def b64(s: String) =
    Base64.getUrlEncoder.withoutPadding.encodeToString(s.getBytes(StandardCharsets.UTF_8))
}
