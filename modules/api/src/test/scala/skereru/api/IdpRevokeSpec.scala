package skereru.api

import cats.effect.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import sbirds.auth.Crypto
import sbirds.devidp.FakeIdp
import sbirds.http.UserEventRoutes
import skereru.auth.ApiKeys
import skereru.db.*

import java.time.Instant
import java.util.UUID
import scala.concurrent.duration.*

/** IdP（sruru）で使えなくなった人を止める（IdpUserEvents・/auth/user-events）。TEST_DATABASE_URL がなければ飛ばす（ApiTestEnv）。 */
class IdpRevokeSpec extends ApiTestEnv {

  /** 開発用のログインの人（Cookie・ID・sub）と、その人の APIキー・OAuth の連携のトークン（アクセストークンと refresh token のハッシュ）. */
  private def person(e: Env, admin: Boolean = false) =
    for {
      name <- IO(s"IdP-${UUID.randomUUID().toString.take(8)}")
      cookie <- devLogin(e, name, admin)
      me <- call(e, cookie, Method.GET, "/api/me").map(_._2)
      uid = UUID.fromString(me.hcursor.get[String]("id").getOrElse(fail(me.noSpaces)))
      k <- call(
        e,
        cookie,
        Method.POST,
        "/api/me/api-keys",
        Some(Json.obj("name" -> "鍵".asJson, "scopes" -> List("read").asJson))
      )
      _ = assertEquals(k._1, Status.Created, k._2.noSpaces)
      key = k._2.hcursor.get[String]("key").getOrElse(fail(k._2.noSpaces))
      (oauth, oprefix) = ApiKeys.generate()
      refresh = Crypto.sha256(s"refresh-$name")
      _ <- new OAuthStore(e.xa).grant(
        uid,
        "skakapo",
        List("read"),
        refresh,
        "skakapo 連携",
        oprefix,
        Crypto.sha256(oauth),
        Instant.now().plusSeconds(3600)
      )
    } yield (cookie, uid, key, oauth, refresh, s"dev:$name")

  private def status(e: Env, who: Who): IO[Status] = call(e, who, Method.GET, "/api/me").map(_._1)

  private def mcp(e: Env, key: String): IO[Status] =
    call(
      e,
      Who.Key(key),
      Method.POST,
      "/mcp",
      Some(Json.obj("jsonrpc" -> "2.0".asJson, "id" -> 1.asJson, "method" -> "tools/list".asJson))
    ).map(_._1)

  /** OAuth の refresh token で新しいアクセストークンを出せるか（出せたら refresh token を入れ替える）. */
  private def refreshes(e: Env, refresh: Array[Byte]): IO[Option[Array[Byte]]] = {
    val next = Crypto.sha256(UUID.randomUUID().toString)
    val (key, prefix) = ApiKeys.generate()
    new OAuthStore(e.xa).refresh(
      "skakapo",
      refresh,
      next,
      "skakapo 連携",
      prefix,
      Crypto.sha256(key),
      Instant.now().plusSeconds(3600)
    )(identity).map(_.map(_ => next))
  }

  private def audits(e: Env, uid: UUID, action: String): IO[Long] =
    sql"select count(*) from audit_log where user_id = $uid and action = $action".query[Long].unique.transact(e.xa)

  withEnv("revoked でセッションが消え、APIキー・連携のトークン・MCP・refresh token も断る. restored で戻る（トークンはそのまま）") { e =>
    val h = new IdpUserEvents(e.users)
    for {
      p <- person(e)
      (cookie, uid, key, oauth, refresh0, sub) = p
      _ <- status(e, Who.Key(oauth)).map(assertEquals(_, Status.Ok))
      _ <- h.revoked(sub, "access_removed")
      _ <- h.revoked(sub, "disabled") // 何度呼ばれても同じ（最初の時刻を残し、理由は新しいもの）
      row <- sql"select idp_revoked_at is not null, idp_revoked_reason from app_user where id = $uid"
        .query[(Boolean, Option[String])].unique.transact(e.xa)
      _ = assertEquals(row, (true, Some("disabled")))
      n <- sql"select count(*) from session where user_id = $uid".query[Long].unique.transact(e.xa)
      _ = assertEquals(n, 0L, "画面のセッションは消す")
      _ <- audits(e, uid, "user.idp_revoked").map(assertEquals(_, 1L, "監査ログは、はじめて止めたときだけ"))
      _ <- status(e, cookie).map(assertEquals(_, Status.Unauthorized))
      _ <- status(e, Who.Key(key)).map(assertEquals(_, Status.Unauthorized))
      _ <- status(e, Who.Key(oauth)).map(assertEquals(_, Status.Unauthorized))
      _ <- mcp(e, key).map(assertEquals(_, Status.Unauthorized))
      _ <- refreshes(e, refresh0).map(r => assertEquals(r.isDefined, false, "連携の refresh token も使えない"))
      _ <- e.users.usable(uid).map(assertEquals(_, false))
      // 管理画面の一覧で分かる
      admin <- devLogin(e, "IdP 管理者", admin = true)
      list <- call(e, admin, Method.GET, "/api/admin/users").map(_._2)
      flag = list.asArray.toList.flatten.find(_.hcursor.get[UUID]("id").toOption.contains(uid))
        .flatMap(_.hcursor.get[Boolean]("idpRevoked").toOption)
      _ = assertEquals(flag, Some(true))
      // 戻す: トークンは消していないので、そのまま使える（消したセッションは戻らない）
      _ <- h.restored(sub) *> h.restored(sub)
      _ <- audits(e, uid, "user.idp_restored").map(assertEquals(_, 1L))
      _ <- status(e, Who.Key(key)).map(assertEquals(_, Status.Ok))
      _ <- status(e, Who.Key(oauth)).map(assertEquals(_, Status.Ok))
      _ <- mcp(e, key).map(assertEquals(_, Status.Ok))
      _ <- refreshes(e, refresh0).map(r => assert(r.isDefined, "戻すと refresh token も使える"))
      _ <- status(e, cookie).map(assertEquals(_, Status.Unauthorized))
      // 知らない sub は何もしない
      _ <- h.revoked(s"nobody-${UUID.randomUUID()}", "deleted")
      _ <- h.restored(s"nobody-${UUID.randomUUID()}")
    } yield ()
  }

  withEnv("restored は管理者が付けた disabled を外さない. OIDC でログインし直すと戻る") { e =>
    val h = new IdpUserEvents(e.users)
    for {
      p <- person(e)
      (_, uid, key, _, _, sub) = p
      _ <- e.users.update(uid, None, None, Some(true), None)
      _ <- h.revoked(sub, "disabled") *> h.restored(sub)
      _ <- e.users.find(uid).map(u => assertEquals(u.map(_.disabled), Some(true)))
      _ <- status(e, Who.Key(key)).map(assertEquals(_, Status.Unauthorized))
      _ <- e.users.update(uid, None, None, Some(false), None)
      // IdP でログインできた（IdP が使ってよいと判断した）ら、印を外す
      _ <- h.revoked(sub, "consent_revoked")
      _ <- status(e, Who.Key(key)).map(assertEquals(_, Status.Unauthorized))
      u <- e.users.login(sub, "戻った人", None, None, create = false)
      _ = assertEquals(u.map(x => (x.id, x.idpRevoked)), Some((uid, false)))
      _ <- status(e, Who.Key(key)).map(assertEquals(_, Status.Ok))
      // 照らし合わせには、開発用のログイン・エージェント専用アカウントの人は入れない
      _ <- e.users.oidcSubs.map(s => assert(!s.contains(sub) && !s.exists(_.startsWith("agent:")), s))
    } yield ()
  }

  withEnv("変更の通知（SSE）は、IdP で止めた人のものを閉じる") { e =>
    for {
      p <- person(e)
      (_, uid, _, _, _, sub) = p
      topic <- fs2.concurrent.Topic[IO, UUID]
      hub = new ChangeHub(new MailStore(e.xa), topic, e.users.usable, recheck = 100.millis)
      events <- hub.events(uid).map(_.getOrElse(fail("通知を開けません")))
      closed <- Ref[IO].of(false)
      running <- (events.compile.drain *> closed.set(true)).start
      _ <- IO.sleep(300.millis)
      _ <- closed.get.map(c => assert(!c, "使える間は開いたまま"))
      _ <- new IdpUserEvents(e.users).revoked(sub, "deleted")
      _ <- running.joinWithNever.timeout(5.seconds)
    } yield ()
  }

  withEnv("/auth/user-events: 署名の合う知らせで止め・戻す. 偽の JWT は 401") { e =>
    val h = new IdpUserEvents(e.users)
    for {
      oidc <- FakeIdp.oidc
      app = UserEventRoutes(oidc, h).orNotFound
      p <- person(e)
      (_, _, key, _, _, sub) = p
      fake <- app.run(FakeIdp.post(FakeIdp.revoked(sub, forged = true)))
      _ = assertEquals(fake.status, Status.Unauthorized)
      _ <- status(e, Who.Key(key)).map(assertEquals(_, Status.Ok))
      ok <- app.run(FakeIdp.post(FakeIdp.revoked(sub, "consent_revoked")))
      _ = assertEquals(ok.status, Status.NoContent)
      _ <- status(e, Who.Key(key)).map(assertEquals(_, Status.Unauthorized))
      back <- app.run(FakeIdp.post(FakeIdp.updated(sub)))
      _ = assertEquals(back.status, Status.NoContent)
      _ <- status(e, Who.Key(key)).map(assertEquals(_, Status.Ok))
    } yield ()
  }

  withEnv("値の変更の知らせで、名前・メールアドレス・画像をログインを待たずに合わせる") { e =>
    def email(sub: String) =
      sql"select email from app_user where oidc_sub = $sub".query[Option[String]].unique.transact(e.xa)
    for {
      p <- person(e)
      sub = p._6
      claims = Json.obj("email" -> s"${UUID.randomUUID()}@example.com".asJson)
      _ <- sbirds.testkit.IdpUpdatedCheck(e.xa, new IdpUserEvents(e.users), sub, "oidc_sub")
      // 確かめ済みか分からないメールアドレスは、OIDC_TRUST_EMAIL のときだけ使う（ログインと同じ）
      _ <- new IdpUserEvents(e.users, trustEmail = true).updated(sub, claims)
      _ <- email(sub).map(assertEquals(_, claims.hcursor.get[String]("email").toOption))
      _ <- new IdpUserEvents(e.users).updated(sub, claims)
      _ <- email(sub).map(assertEquals(_, None))
    } yield ()
  }
}
