package skereru.api

import cats.effect.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import io.circe.Json
import org.http4s.*
import sbirds.db.IdpAvatar

import java.util.UUID

/** アイコンの sruru との連携（IdpAvatar・AvatarRoutes）。TEST_DATABASE_URL がなければ飛ばす（ApiTestEnv）。 */
class AvatarSyncSpec extends ApiTestEnv {

  /** PNG の先頭のバイト（種類の判定に通る）. */
  private val png = Array[Byte](0x89.toByte, 'P', 'N', 'G', 0x0d, 0x0a, 0x1a, 0x0a) ++ Array.fill[Byte](32)(0)

  private def send(e: Env, who: Who.Cookie, method: Method): IO[Status] = {
    val r = Request[IO](method, Uri.unsafeFromString("/api/me/avatar")).addCookie(who.name, who.value)
      .putHeaders("X-Skereru" -> "1")
    e.app.run(if method == Method.PUT then r.withEntity(png) else r).map(_.status)
  }

  private def me(e: Env, who: Who): IO[Json] = call(e, who, Method.GET, "/api/me").map(_._2)
  private def url(j: Json): String = j.hcursor.get[String]("avatarUrl").getOrElse("")
  private def synced(j: Json): Boolean = j.hcursor.get[Boolean]("avatarSynced").getOrElse(false)

  withEnv("連携中は IdP のアイコンを出し、上げる・外すは sruru に送る（保存したアイコンは残る）. OFF に戻すと元に戻る") { e =>
    val name = s"Avatar-${UUID.randomUUID().toString.take(8)}"
    val picture = s"http://idp.test/avatars/$name"
    for {
      who <- devLogin(e, name, admin = false)
      uid <- me(e, who).map(j => UUID.fromString(j.hcursor.get[String]("id").getOrElse(fail(j.noSpaces))))
      _ <- sql"update app_user set avatar_url = $picture where id = $uid".update.run.transact(e.xa)
      // 連携していないとき: このサービスに保存し、保存した画像を出す
      st <- send(e, who, Method.PUT)
      _ = assertEquals(st, Status.NoContent)
      before <- me(e, who)
      _ = assert(url(before).startsWith(s"/api/users/$uid/avatar?v="), url(before))
      _ = assert(!synced(before))
      _ <- IO(IdpAvatar.set(true)).bracket { _ =>
        for {
          on <- me(e, who)
          _ = assertEquals(url(on), picture)
          _ = assert(synced(on))
          up <- send(e, who, Method.PUT)
          _ = assertEquals(up, Status.NoContent)
          _ = assert(e.avatarCalls.contains(Method.PUT -> s"dev:$name"), e.avatarCalls.toString)
          // 上げ直した直後に新しい画像が出るよう、IdP の URL に版が付く
          after <- me(e, who)
          _ = assert(url(after).startsWith(s"$picture?v="), url(after))
          del <- send(e, who, Method.DELETE)
          _ = assertEquals(del, Status.NoContent)
          _ = assert(e.avatarCalls.contains(Method.DELETE -> s"dev:$name"), e.avatarCalls.toString)
          // 保存したアイコンには触らない
          kept <- sql"select count(*) from user_avatar where user_id = $uid".query[Long].unique.transact(e.xa)
          _ = assertEquals(kept, 1L)
        } yield ()
      }(_ => IO(IdpAvatar.set(false)))
      off <- me(e, who)
      _ = assertEquals(url(off), url(before))
      _ = assert(!synced(off))
    } yield ()
  }
}
