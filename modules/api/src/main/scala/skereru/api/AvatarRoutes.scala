package skereru.api

import java.util.UUID

import skereru.core.ErrorCode

import cats.effect.*
import org.http4s.*
import sbirds.http.AvatarSync
import sbirds.shared.LibErrorCode
import skereru.db.{AgentAccounts, AuthSession, AvatarStore}
import skereru.shared.AvatarImage

/**
 * 自分のアイコンの保存・削除と、アイコンの画像. 保存しなければ IdP（sruru など）の画像を使う.
 * アイコンを sruru と連携しているあいだ（avatarSync.enabled）は、このサービスには保存せず sruru に送る（外すのも sruru）.
 * 保存してあるアイコンには触らない（連携をやめれば、また出る）.
 */
final class AvatarRoutes(avatars: AvatarStore, avatarSync: AvatarSync, val sessions: SessionAuth)
  extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    // 画像そのもの（PNG・JPEG・GIF・WebP、1MB まで）を本文にして送る. 種類は先頭のバイトで確かめる
    case req @ PUT -> Root / "api" / "me" / "avatar" => putMeAvatar(req)
    case req @ DELETE -> Root / "api" / "me" / "avatar" => deleteMeAvatar(req)
    case req @ GET -> Root / "api" / "users" / UuidVar(id) / "avatar" => getUserAvatar(req, id)
  }

  private def putMeAvatar(req: Request[IO]): IO[Response[IO]] =
    sessionOnly(req) { s =>
      withImage(req, AvatarImage.MaxBytes, ErrorCode.AvatarTooLarge, ErrorCode.AvatarTypeUnsupported)((ct, data) =>
        if avatarSync.enabled then
          synced(s)(sub =>
            avatarSync.upload(sub, data, ct).flatMap {
              case Left(e) => err(LibErrorCode.AvatarSyncUploadFailed, e)
              case Right(_) => IO.realTimeInstant.flatMap(avatars.bustIdpAvatar(s.user.id, _)) *> NoContent()
            }
          )
        else avatars.saveAvatar(s.user.id, ct, data) *> NoContent()
      )
    }

  private def deleteMeAvatar(req: Request[IO]): IO[Response[IO]] =
    sessionOnly(req) { s =>
      if avatarSync.enabled then
        synced(s)(sub =>
          avatarSync.remove(sub).flatMap {
            case Left(e) => err(LibErrorCode.AvatarSyncUploadFailed, e)
            case Right(_) => IO.realTimeInstant.flatMap(avatars.bustIdpAvatar(s.user.id, _)) *> NoContent()
          }
        )
      else avatars.deleteAvatar(s.user.id) *> NoContent()
    }

  private def getUserAvatar(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req) { _ =>
      avatars.avatar(id).flatMap(imageOr(_, ErrorCode.AvatarNotFound))
    }

  /**
   * 連携中に、sruru の利用者（sub）として f を行う. sruru にいない人（エージェント専用アカウント・管理者が作って未ログインの人）は断る
   * （ここに保存しても、連携中は表示に使わないので、変わらないまま成功したように見えてしまうため）.
   */
  private def synced(s: AuthSession)(f: String => IO[Response[IO]]): IO[Response[IO]] =
    s.user.oidcSub.filterNot(AgentAccounts.isAgent(_: String)) match {
      case Some(sub) => f(sub)
      case None => err(ErrorCode.AvatarSyncNoAccount)
    }
}
