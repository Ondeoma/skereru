package skereru.api

import cats.effect.IO
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import skereru.shared.*

/** MCP の upload_attachment で上げたファイルを、下書きに付ける（send スコープが無くてもできる）. */
class McpUploadSpec extends ApiTestEnv {

  /** ツールが返した curl の券で、受け口に中身を送る. */
  private def putByTicket(app: HttpApp[IO], text: String, body: Array[Byte]): IO[(Status, String)] = {
    val ticket = "X-Upload-Ticket: ([^']+)'".r.findFirstMatchIn(text).getOrElse(fail(text)).group(1)
    app.run(
      Request[IO](Method.PUT, Uri.unsafeFromString("/mcp/uploads"))
        .withEntity(body)(using EntityEncoder.byteArrayEncoder)
        .putHeaders("X-Upload-Ticket" -> ticket)
    ).flatMap(r => r.bodyText.compile.string.map((r.status, _)))
  }

  withEnv("MCP: upload_attachment（base64・券）で上げ、save_draft で下書きに付く. read だけのキーでは上げられない") { e =>
    def tool(key: String, name: String, args: Json): IO[(Boolean, String)] =
      call(
        e,
        Who.Key(key),
        Method.POST,
        "/mcp",
        Some(Json.obj(
          "jsonrpc" -> "2.0".asJson,
          "id" -> 1.asJson,
          "method" -> "tools/call".asJson,
          "params" -> Json.obj("name" -> name.asJson, "arguments" -> args)
        ))
      ).map { r =>
        val c = r._2.hcursor.downField("result")
        (
          c.get[Boolean]("isError").getOrElse(true),
          c.downField("content").downArray.get[String]("text").getOrElse(r._2.noSpaces)
        )
      }
    def id(k: String, t: String) = s"$k=(\\S+)".r.findFirstMatchIn(t).getOrElse(fail(t)).group(1)
    for {
      who <- devLogin(e, "添付の人", admin = true)
      sender <- sendable(e, who, "mcpup")
      key = (scopes: List[String]) =>
        call(
          e,
          who,
          Method.POST,
          "/api/me/api-keys",
          Some(Json.obj("name" -> "claude".asJson, "scopes" -> scopes.asJson))
        ).map(_._2.hcursor.get[String]("key").toOption.get)
      k <- key(List("read", "write"))
      b64 = java.util.Base64.getEncoder.encodeToString("手順".getBytes("UTF-8"))
      a <- tool(k, "upload_attachment", Json.obj("name" -> "手順.txt".asJson, "data" -> b64.asJson))
      _ = assert(!a._1, a._2)
      c <- tool(k, "upload_attachment", Json.obj("name" -> "見積.pdf".asJson))
      up <- putByTicket(e.app, c._2, Array[Byte](1, 2, 3))
      _ = assertEquals(up._1, Status.Created, up._2)
      d <- tool(
        k,
        "save_draft",
        Json.obj(
          "from" -> sender._2.asJson,
          "to" -> List("b@example.com").asJson,
          "subject" -> "見積".asJson,
          "body" -> "お送りします。".asJson,
          "uploadIds" -> List(id("upload_id", a._2), id("upload_id", up._2)).asJson
        )
      )
      _ = assert(!d._1, d._2)
      open <- call(e, who, Method.GET, s"/api/drafts/${id("draft_id", d._2)}")
      _ = assertEquals(
        open._2.as[ComposeResumeDto].toOption.map(_.uploads.map(_.filename).sorted),
        Some(List("手順.txt", "見積.pdf").sorted),
        open._2.noSpaces
      )
      // 送信は send スコープが要る. 上げるのは write か send
      s <- tool(k, "send_message", Json.obj("to" -> List("b@example.com").asJson))
      _ = assert(s._1 && s._2.contains("send"), s._2)
      r <- key(List("read")).flatMap(tool(_, "upload_attachment", Json.obj("name" -> "x".asJson)))
      _ = assert(r._1, r._2)
      w <- key(List("read", "send")).flatMap(tool(_, "upload_attachment", Json.obj("name" -> "x".asJson)))
      _ = assert(!w._1, w._2)
    } yield ()
  }
}
