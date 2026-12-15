package skereru.api

import io.circe.syntax.*
import org.http4s.*
import skereru.core.{Html, Mime}
import skereru.shared.*

import java.nio.charset.StandardCharsets

/** 本文の途中に入れた画像: 送る・保存するときは cid: の画像になり、下書きを開くとアップロードに戻る. */
class ComposeImageSpec extends ApiTestEnv {

  private val png = Array[Byte](0x89.toByte, 'P', 'N', 'G', 1, 2, 3)

  test("本文の画像の URL からアップロードの ID を取り出す（ほかのサーバーの URL・形の違うものは除く）") {
    val id = java.util.UUID.randomUUID()
    assertEquals(UploadDto.idOf(UploadDto.url(id)), Some(id))
    assertEquals(UploadDto.idOf(UploadDto.url(id) + "?v=1"), Some(id))
    assertEquals(UploadDto.idOf(s"https://example.com/api/uploads/$id"), None)
    assertEquals(UploadDto.idOf("/api/uploads/not-a-uuid"), None)
  }

  withEnv("本文の画像は cid: で参照する部品になり、添付とは分かれる. 下書きを開くと、本文と添付のアップロードに戻る") { e =>
    for {
      // 利用者は実行ごとに作る（同じ名前だと、前の実行のアップロードが残り、未送信のアップロードの上限に当たる）
      who <- devLogin(e, s"image-${java.util.UUID.randomUUID().toString.take(8)}", admin = true)
      (uid, addr) <- sendable(e, who, "image")
      img <- e.mailSvc.upload(uid, "図.png", "image/png", png).map(_.fold(x => fail(x.message), identity))
      pdf <- e.mailSvc.upload(uid, "見積書.pdf", "application/pdf", "pdf".getBytes)
        .map(_.fold(x => fail(x.message), identity))
      html = s"""<p>前<img src="${UploadDto.url(img.id)}" alt="図.png">後</p>"""

      dr <- call(
        e,
        who,
        Method.POST,
        "/api/drafts",
        Some(ComposeReq(addr, Nil, Nil, Nil, "画像", "前後", Some(html), List(img.id, pdf.id), None, None, None).asJson)
      )
      _ = assertEquals(dr._1, Status.Created, dr._2.noSpaces)
      draft = java.util.UUID.fromString(dr._2.hcursor.get[String]("draftId").toOption.get)

      // 保存したメッセージ: 画像は multipart/related の中で Content-ID 付き、PDF はふつうの添付
      raw <- e.mailSvc.raw(uid, draft).map(_.toOption.get._2)
      root = Mime.parse(raw)
      leaves = root.leaves().map(_._2)
      htmlPart = leaves.find(_.mimeType == "text/html").get
      image = leaves.find(_.mimeType == "image/png").get
      file = leaves.find(_.mimeType == "application/pdf").get
      cid = image.contentId.getOrElse(fail("画像に Content-ID がありません"))
      _ = assert(new String(raw, StandardCharsets.UTF_8).contains("multipart/related"))
      _ = assertEquals(Html.imageSources(Mime.text(raw, htmlPart)), List(s"cid:$cid"))
      _ = assert(!image.isAttachment)
      _ = assert(file.isAttachment && file.contentId.isEmpty)

      // 自分のアップロードは見られる. ほかの人のものは見られない
      own <- e.mailSvc.uploadContent(uid, img.id)
      _ = assertEquals(own.map(_._3.toList), Right(png.toList))
      other <- e.mailSvc.uploadContent(java.util.UUID.randomUUID(), img.id)
      _ = assert(other.isLeft)

      // 下書きを開く: 画像と添付はアップロードに作り直し、本文の画像はそのアップロードの URL になる
      op <- call(e, who, Method.GET, s"/api/drafts/$draft")
      _ = assertEquals(op._1, Status.Ok, op._2.noSpaces)
      back = op._2.as[ComposeResumeDto].toOption.getOrElse(fail(op._2.noSpaces))
      newImg = back.uploads.find(_.contentType == "image/png").get
      _ = assertEquals(back.uploads.map(_.filename).sorted, List("図.png", "見積書.pdf").sorted)
      _ = assertEquals(back.req.uploadIds.toSet, back.uploads.map(_.id).toSet)
      _ = assertEquals(back.req.html.toList.flatMap(Html.imageSources), List(UploadDto.url(newImg.id)))
    } yield ()
  }
}
