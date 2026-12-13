package skereru.api

import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import skereru.shared.*

import java.util.UUID

/** skakapo（AI）との連携: 要点から本文の下書きを作る. 返信なら、スレッドのメールも材料に渡す. */
class SkakapoSpec extends ApiTestEnv {

  private def str(j: Json, k: String): String = j.hcursor.get[String](k).getOrElse(fail(s"$k がありません: ${j.noSpaces}"))

  withEnv("連携していなければ断る. 連携したら、要点とスレッドから下書きを作る. クレジットがなければ知らせる") { e =>
    val k = e.skakapo
    def req(instruction: String, inReplyTo: Option[UUID], addr: String, draft: String = "") =
      Some(DraftAssistReq(instruction, inReplyTo, "Re: 打ち合わせ", List("佐藤 <sato@example.com>"), addr, draft).asJson)
    for {
      who <- devLogin(e, "skakapo-a", admin = true)
      (uid, addr) <- sendable(e, who, "skakapo")

      // 連携していない
      _ <- e.tokens.deleteToken(uid, "skakapo")
      ng <- call(e, who, Method.POST, "/api/integrations/skakapo/draft", req("了解", None, addr))
      _ = assertEquals(ng._1, Status.BadRequest)
      _ = assertEquals(str(ng._2, "code"), "SKERERU-4402")

      // 連携した
      _ <- e.tokens.saveToken(
        uid,
        "skakapo",
        e.box.encrypt("skakapo-token", sbirds.links.LinkClient.tokenContext(uid, "skakapo"))
      )
      // 要点が空なら、skakapo に送らずに断る
      empty <- call(e, who, Method.POST, "/api/integrations/skakapo/draft", req("  ", None, addr))
      _ = assertEquals(str(empty._2, "code"), "SKERERU-4405")
      _ = assert(k.requests.isEmpty)

      // 返信するメール（ここでは下書き）. 引用の行は材料から除く
      dr <- call(
        e,
        who,
        Method.POST,
        "/api/drafts",
        Some(ComposeReq(addr, Nil, Nil, Nil, "打ち合わせ", "来週どこかでお時間いただけますか？\n> 前のメール", None, Nil, None, None, None).asJson)
      )
      _ = assertEquals(dr._1, Status.Created, dr._2.noSpaces)
      mid = UUID.fromString(str(dr._2, "draftId"))
      ok <- call(e, who, Method.POST, "/api/integrations/skakapo/draft", req("了解。来週火曜の午後で", Some(mid), addr, "いまの本文"))
      _ = assertEquals(ok._1, Status.Ok, ok._2.noSpaces)
      _ = assertEquals(str(ok._2, "text"), "承知しました。\n来週火曜の午後で調整します。")
      sent = k.requests.poll()
      c = sent.hcursor
      _ = assertEquals(c.get[String]("instruction").toOption, Some("了解。来週火曜の午後で"))
      _ = assertEquals(c.get[String]("draft").toOption, Some("いまの本文"))
      _ = assertEquals(c.get[String]("sender").toOption, Some(s"skakapo-a <$addr>"))
      thread = c.downField("thread").as[List[Json]].getOrElse(Nil)
      _ = assertEquals(thread.flatMap(_.hcursor.get[String]("text").toOption), List("来週どこかでお時間いただけますか？"))

      // 他人のメールは材料にできない
      other <- call(e, who, Method.POST, "/api/integrations/skakapo/draft", req("了解", Some(UUID.randomUUID()), addr))
      _ = assertEquals(other._1, Status.NotFound)

      // クレジットを使い切っていれば知らせる
      nc <- call(e, who, Method.POST, "/api/integrations/skakapo/draft", req("残高なし", None, addr))
      _ = assertEquals(str(nc._2, "code"), "SKERERU-4404")

      // トークンが失効していたら、連携を外す
      _ <- e.tokens.saveToken(
        uid,
        "skakapo",
        e.box.encrypt("old-token", sbirds.links.LinkClient.tokenContext(uid, "skakapo"))
      )
      ex <- call(e, who, Method.POST, "/api/integrations/skakapo/draft", req("了解", None, addr))
      _ = assertEquals(str(ex._2, "code"), "SKERERU-4402")
      st <- call(e, who, Method.GET, "/api/integrations/skakapo").map(_._2)
      _ = assertEquals(st.hcursor.get[Boolean]("connected").toOption, Some(false))
    } yield ()
  }

  test("引用の行は除く. 全部が引用なら残す") {
    assertEquals(DraftAssistService.withoutQuote("本文\n> 引用\n 続き"), "本文\n 続き".trim)
    assertEquals(DraftAssistService.withoutQuote("> 全部引用"), "> 全部引用")
  }
}
