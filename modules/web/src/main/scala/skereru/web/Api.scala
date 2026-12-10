package skereru.web

import io.circe.*
import io.circe.syntax.*
import org.scalajs.dom
import skereru.shared.*

import java.util.UUID
import scala.concurrent.Future
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js

/**
 * バックエンドの REST API（共通部分は sbirds-lib の ApiBase）. 401 はログイン画面へ、エラーは {"error": ...} の文言にする.
 * 要求には X-Skereru ヘッダー（Main で Fetch.extraHeaders に設定）を付ける（サーバーはこれがない Cookie の更新を拒否する＝CSRF 対策）.
 */
object Api extends sbirds.web.ApiBase {

  /** バイナリの本文を送る（application/octet-stream）. */
  def postBytes[A: Decoder](url: String, bytes: js.typedarray.Uint8Array): Future[A] =
    postRaw[A](url, bytes.asInstanceOf[dom.BodyInit], Some("application/octet-stream"))

  /** 画像などをそのまま（Content-Type はファイルの種類）PUT で送る. */
  def putBlob(url: String, data: dom.Blob): Future[Unit] = putRaw[Json](url, data, Some(data.`type`)).map(_ => ())

  /** ファイルを multipart/form-data（file）で送る. */
  def upload(file: dom.File): Future[UploadDto] = postFile[UploadDto]("/api/uploads", file, file.name)

  // ---------------------------------------------------------------- よく使うもの

  def clientConfig(): Future[ClientConfigDto] = get[ClientConfigDto]("/api/client-config")
  def me(): Future[MeDto] = get[MeDto]("/api/me")

  /** ログアウトして、次に開く URL（IdP のログアウト画面か「/」）を返す. */
  def logout(): Future[String] = post[Json]("/auth/logout").map(_.hcursor.get[String]("redirect").getOrElse("/"))
  def devLogin(name: String, email: String, admin: Boolean, returnTo: String): Future[Json] =
    post[Json](
      "/auth/dev-login",
      Json.obj("name" -> name.asJson, "email" -> email.asJson, "admin" -> admin.asJson, "returnTo" -> returnTo.asJson)
    )

  def mailboxes(): Future[List[MailboxDto]] = get[List[MailboxDto]]("/api/mailboxes")
  def messages(box: Option[UUID], q: String, offset: Int, limit: Int): Future[MessageListDto] =
    get[MessageListDto]("/api/messages" + query(
      "mailboxId" -> box.map(_.toString),
      "q" -> Some(q),
      "offset" -> Some(offset.toString),
      "limit" -> Some(limit.toString)
    ))

  /** スレッドを開き、未読だったものを既読にする（既読にするのは POST の更新で。GET では状態を変えない）. */
  def thread(id: UUID): Future[ThreadDto] =
    get[ThreadDto](s"/api/messages/$id/thread").flatMap { t =>
      val unread = t.messages.filterNot(_.summary.seen).map(_.summary.id)
      val read = t.copy(messages = t.messages.map(m => m.copy(summary = m.summary.copy(seen = true))))
      if (unread.isEmpty) Future.successful(t)
      else update(UpdateMessagesReq.of(unread).copy(seen = Some(true))).map(_ => read).recover { case _ => t }
    }

  /** 一覧と同じ条件のメッセージの ID（ページをまたいで選ぶ）. */
  def messageIds(box: Option[UUID], q: String): Future[MessageIdsDto] =
    get[MessageIdsDto]("/api/messages/ids" + query("mailboxId" -> box.map(_.toString), "q" -> Some(q)))

  /** サーバーが1回に受け付ける ID の数（ページをまたいで選んだときは、分けて送る）. */
  private val Chunk = 1000

  /** ID を Chunk 件ずつに分けて順に送り、件数を足す. */
  def chunked(ids: List[UUID])(send: List[UUID] => Future[UpdatedDto]): Future[UpdatedDto] =
    ids.grouped(Chunk).toList match {
      case Nil => send(Nil)
      case gs => gs.foldLeft(Future.successful(UpdatedDto(0)))((f, g) =>
          f.flatMap(a => send(g).map(d => UpdatedDto(a.count + d.count)))
        )
    }

  def update(r: UpdateMessagesReq): Future[UpdatedDto] =
    chunked(r.ids)(g => post[UpdatedDto]("/api/messages/update", r.copy(ids = g).asJson))
  def contacts(q: String): Future[List[ContactDto]] = get[List[ContactDto]]("/api/contacts" + query("q" -> Some(q)))

}
