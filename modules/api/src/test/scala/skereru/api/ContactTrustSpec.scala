package skereru.api

import java.util.UUID

/** 送ったことのある相手（取引先）の記録: よく似たドメインの判定で守るドメインと、初めての差出人の注意. */
class ContactTrustSpec extends ApiTestEnv {

  withEnv("送った相手・保存した相手のドメインだけを守るドメインにし、受信で覚えただけの相手は初めての差出人とみなす") { e =>
    val tag = UUID.randomUUID().toString.take(8)
    val partner = s"partner-$tag.example"
    val stranger = s"stranger-$tag.example"
    for {
      who <- devLogin(e, s"trust-$tag", admin = false)
      me <- call(e, who, org.http4s.Method.GET, "/api/me").map(_._2)
      uid = UUID.fromString(me.hcursor.get[String]("id").toOption.get)
      _ <- e.users.touchContacts(uid, List(s"a@$partner" -> None), sent = true)
      _ <- e.users.touchContacts(uid, List(s"x@$stranger" -> None))
      trusted <- e.users.trustedContactDomains(List(uid))
      firstStranger <- e.users.isFirstContact(uid, s"x@$stranger")
      firstPartner <- e.users.isFirstContact(uid, s"A@$partner")
      firstUnknown <- e.users.isFirstContact(uid, s"nobody@$stranger")
      // 2 通目が届いたら、もう初めてではない
      _ <- e.users.touchContacts(uid, List(s"x@$stranger" -> None))
      secondStranger <- e.users.isFirstContact(uid, s"x@$stranger")
    } yield {
      assert(trusted.contains(partner), trusted)
      assert(!trusted.contains(stranger), trusted)
      assert(firstStranger)
      assert(!firstPartner)
      assert(firstUnknown)
      assert(!secondStranger)
    }
  }
}
