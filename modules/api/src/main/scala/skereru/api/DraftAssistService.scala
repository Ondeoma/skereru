package skereru.api

import cats.effect.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import sbirds.links.{LinkClient, LinkFailure}
import sbirds.shared.AppError
import skereru.core.ErrorCode
import skereru.db.User
import skereru.shared.*

import java.time.ZoneId
import java.time.format.DateTimeFormatter
import java.util.UUID
import scala.concurrent.duration.*

/**
 * skakapo（AI のエージェント）との連携: 要点から、メールの本文の下書きを作る（Gmail の「下書きを作成」のように）.
 * 本人が OAuth で連携したトークン（compose）で、skakapo の POST /api/compose/draft を呼ぶ. 費用は本人の skakapo のクレジットに数える.
 * 返信なら、本人が読めるスレッド（返信するメールまで）を材料に渡す.
 */
final class DraftAssistService(link: LinkClient, mailSvc: MailService) {

  import DraftAssistService.*

  def draft(user: User, r: DraftAssistReq): Res[DraftAssistDto] =
    if r.instruction.trim.isEmpty then IO.pure(Left(AppError(ErrorCode.DraftInstructionRequired)))
    else if r.instruction.length > MaxInstruction || r.draft.length > MaxDraft then
      IO.pure(Left(AppError(ErrorCode.DraftInputTooLong)))
    else
      thread(user, r.inReplyTo).flatMap {
        case Left(e) => IO.pure(Left(e))
        case Right(mails) =>
          val body = Json.obj(
            "instruction" -> r.instruction.trim.asJson,
            "subject" -> r.subject.take(1000).asJson,
            "to" -> r.to.take(50).asJson,
            "sender" -> Option(r.from).filter(_.nonEmpty).map(f => s"${user.name} <$f>").asJson,
            "thread" -> mails.asJson,
            "draft" -> r.draft.asJson
          )
          link.call(user.id, Request[IO](Method.POST, link.api("/api/compose/draft")).withEntity(body), Timeout)(
            _.as[Json]
          ).map {
            case Right(j) =>
              j.hcursor.get[String]("text").toOption.map(t => DraftAssistDto(t.trim)).filter(_.text.nonEmpty)
                .toRight(AppError(ErrorCode.SkakapoRequestFailed, Some("AI の応答を読めません")))
            case Left(f) => Left(failure(f))
          }
      }

  /** 返信するメールまでのスレッド（古い順）. 新しいメールなら空. */
  private def thread(user: User, inReplyTo: Option[UUID]): Res[List[Mail]] =
    inReplyTo match {
      case None => IO.pure(Right(Nil))
      case Some(id) =>
        mailSvc.thread(user.id, id).map(_.map { t =>
          val upTo = t.messages.indexWhere(_.summary.id == id)
          val ms = if upTo >= 0 then t.messages.take(upTo + 1) else t.messages
          val zone = scala.util.Try(ZoneId.of(user.timezone)).getOrElse(ZoneId.of("UTC"))
          ms.takeRight(MaxMails).map(m =>
            Mail(
              m.summary.from.fold("（差出人なし）")(a => a.name.fold(a.address)(n => s"$n <${a.address}>")),
              DateFmt.withZone(zone).format(m.summary.date),
              withoutQuote(m.text)
            )
          )
        })
    }
}

object DraftAssistService {

  /** skakapo に渡す材料のメール（skakapo の ComposeMailDto と同じ形）. */
  final case class Mail(from: String, date: String, text: String) derives io.circe.Encoder.AsObject

  val MaxInstruction = 2000
  val MaxDraft = 20000
  val MaxMails = 30

  /** Claude の応答を待つので、ふつうの連携の呼び出しより長く待つ. */
  val Timeout: FiniteDuration = 90.seconds

  private val DateFmt = DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm")

  /** 引用（> で始まる行）は前のメールと重なるので除く. 全部が引用なら、そのまま残す. */
  def withoutQuote(text: String): String = {
    val kept = text.linesIterator.filterNot(_.trim.startsWith(">")).mkString("\n").trim
    if kept.isEmpty then text.trim else kept
  }

  def failure(f: LinkFailure): AppError = f match {
    case LinkFailure.NotConnected => AppError(ErrorCode.SkakapoNotConnected)
    case LinkFailure.Expired =>
      AppError(ErrorCode.SkakapoNotConnected, Some("AI のサービスとの連携が切れています。設定の「連携」で連携し直してください"))
    case LinkFailure.Rejected(402) => AppError(ErrorCode.SkakapoCreditExhausted)
    case LinkFailure.Rejected(400) => AppError(ErrorCode.DraftInputTooLong)
    case LinkFailure.Rejected(503) =>
      AppError(ErrorCode.SkakapoRequestFailed, Some("AI を使えません（AI のサービスの管理者が設定していません）"))
    case LinkFailure.Rejected(code) => AppError(ErrorCode.SkakapoRequestFailed, Some(s"AI のサービスが $code を返しました"))
    case LinkFailure.Unreachable(_) => AppError(ErrorCode.SkakapoRequestFailed, Some("AI のサービスに接続できませんでした"))
  }
}
