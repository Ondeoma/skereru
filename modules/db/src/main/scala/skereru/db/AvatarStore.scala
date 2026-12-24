package skereru.db

import sbirds.db.*
import cats.effect.*
import doobie.*

/** ユーザーが保存したアイコン（sbirds-lib の SavedAvatar）. あれば IdP の画像（app_user.avatar_url）より優先して表示する. */
final class AvatarStore(xa: Transactor[IO]) extends TxStore(xa) with SavedAvatar
