package skereru.api

import cats.syntax.all.*
import io.circe.syntax.*
import org.http4s.*
import skereru.shared.*

import java.util.UUID

/** ページをまたいで選ぶ: 一覧と同じ条件のメッセージの ID. */
class MessageIdsSpec extends ApiTestEnv {

  withEnv("一覧と同じ条件・並びの ID を返す. 条件（is:starred など）を足すと絞れる. ほかの人のメールボックスは見られない") { e =>
    for {
      who <- devLogin(e, "ids-a", admin = true)
      (_, addr) <- sendable(e, who, "ids")
      made <- (1 to 3).toList.traverse(i =>
        call(
          e,
          who,
          Method.POST,
          "/api/drafts",
          Some(ComposeReq(addr, Nil, Nil, Nil, s"選択 $i", "本文", None, Nil, None, None, None).asJson)
        )
          .map(r => UUID.fromString(r._2.hcursor.get[String]("draftId").toOption.get))
      )
      boxes <- call(e, who, Method.GET, "/api/mailboxes").map(_._2.as[List[MailboxDto]].toOption.get)
      drafts = boxes.find(_.specialUse.contains(SpecialUse.Drafts)).get
      _ <- call(
        e,
        who,
        Method.POST,
        "/api/messages/update",
        Some(UpdateMessagesReq.of(List(made.head)).copy(flagged = Some(true)).asJson)
      )
      all <- call(e, who, Method.GET, s"/api/messages/ids?mailboxId=${drafts.id}")
      list <- call(e, who, Method.GET, s"/api/messages?mailboxId=${drafts.id}&limit=200")
      starred <- call(e, who, Method.GET, s"/api/messages/ids?mailboxId=${drafts.id}&q=is:starred")
      unstarred <- call(e, who, Method.GET, s"/api/messages/ids?mailboxId=${drafts.id}&q=is:unstarred")
      other <- devLogin(e, "ids-b", admin = false)
      ng <- call(e, other, Method.GET, s"/api/messages/ids?mailboxId=${drafts.id}")
    } yield {
      val ids = all._2.as[MessageIdsDto].toOption.getOrElse(fail(all._2.noSpaces))
      assert(made.forall(ids.ids.contains), ids)
      assert(!ids.capped)
      // 一覧と同じ並び
      assertEquals(ids.ids, list._2.as[MessageListDto].toOption.get.items.map(_.id))
      // テストの DB には前の実行の下書きも残るので、このテストで作ったものだけで確かめる
      assertEquals(starred._2.as[MessageIdsDto].toOption.get.ids.filter(made.contains), List(made.head))
      val un = unstarred._2.as[MessageIdsDto].toOption.get.ids
      assert(!un.contains(made.head) && made.tail.forall(un.contains), un)
      assertEquals(ng._1, Status.NotFound)
    }
  }
}
