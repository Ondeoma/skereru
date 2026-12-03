package skereru.core

import munit.FunSuite
import skereru.shared.*

/** Gmail のフィルタ（mailFilters.xml）の置き換え. */
class GmailFiltersSpec extends FunSuite {

  private def xml(entries: Map[String, String]*): String =
    """<?xml version='1.0' encoding='UTF-8'?><feed xmlns='http://www.w3.org/2005/Atom' xmlns:apps='http://schemas.google.com/apps/2006'>""" +
      entries.map(e =>
        "<entry><category term='filter'></category><title>Mail Filter</title>" +
          e.map((k, v) =>
            s"<apps:property name='$k' value='${v.replace("'", "&apos;").replace("\"", "&quot;")}'/>"
          ).mkString +
          "</entry>"
      ).mkString + "</feed>"

  private def conv(es: Map[String, String]*) = GmailFilters.convert(xml(es*)).fold(e => fail(e), identity)

  test("差出人・ラベル・アーカイブ・既読") {
    val (rs, skipped) =
      conv(Map(
        "from" -> "news@example.com",
        "label" -> "お知らせ/メルマガ",
        "shouldArchive" -> "true",
        "shouldMarkAsRead" -> "true"
      ))
    assertEquals(skipped, 0)
    val r = rs.head.rule
    assertEquals(r.conditions, List(RuleConditionDto(RuleField.From, RuleOp.Contains, "news@example.com", None)))
    assertEquals(
      r.actions,
      List(RuleActionDto(RuleAction.Move, Some("お知らせ/メルマガ")), RuleActionDto(RuleAction.MarkRead, None))
    )
    assert(r.enabled && r.matchAll)
    assertEquals(rs.head.notes, Nil)
  }

  test("「または」は規則を分け、「含まない」の「または」は「かつ」に並べる") {
    val (rs, _) = conv(Map(
      "from" -> "a@example.com OR {b@example.com c@example.com}",
      "subject" -> "\"請求書 送付\"",
      "doesNotHaveTheWord" -> "広告 OR セール",
      "shouldStar" -> "true"
    ))
    assertEquals(rs.size, 3)
    assertEquals(rs.map(_.rule.conditions.head.value), List("a@example.com", "b@example.com", "c@example.com"))
    assertEquals(
      rs.head.rule.conditions.tail,
      List(
        RuleConditionDto(RuleField.Subject, RuleOp.Contains, "請求書 送付", None),
        RuleConditionDto(RuleField.Body, RuleOp.NotContains, "広告", None),
        RuleConditionDto(RuleField.Body, RuleOp.NotContains, "セール", None)
      )
    )
    assert(rs.head.notes.exists(_.contains("3 個の規則")))
  }

  test("検索の書き方: list:・from: は置き換え、has: などは落として規則を無効にする") {
    val (rs, _) = conv(Map("hasTheWord" -> "list:dev.example.com has:attachment -下書き", "shouldTrash" -> "true"))
    val r = rs.head.rule
    assertEquals(
      r.conditions,
      List(
        RuleConditionDto(RuleField.ListId, RuleOp.Contains, "dev.example.com", None),
        RuleConditionDto(RuleField.Body, RuleOp.NotContains, "下書き", None)
      )
    )
    assert(!r.enabled)
    assert(rs.head.notes.exists(_.contains("has:attachment")), rs.head.notes)
  }

  test("ラベルだけ（アーカイブしない）は注意書き. 転送は無効にしておく") {
    val (rs, _) = conv(Map("to" -> "team@example.com", "label" -> "チーム", "forwardTo" -> "me@example.org"))
    val c = rs.head
    assert(!c.rule.enabled)
    assert(c.notes.exists(_.contains("受信トレイに残りました")) && c.notes.exists(_.contains("転送先")), c.notes)
    assertEquals(c.rule.conditions.head.field, RuleField.Recipient)
  }

  test("動作のないフィルタ・条件のないフィルタは置き換えない") {
    val (rs, skipped) =
      conv(Map("from" -> "x@example.com", "shouldAlwaysMarkAsImportant" -> "true"), Map("label" -> "a"))
    assertEquals((rs, skipped), (Nil, 2))
  }

  test("XML でないもの・DTD（外部の実体）を含むものは読まない") {
    assert(GmailFilters.convert("not xml").isLeft)
    val xxe =
      """<?xml version="1.0"?><!DOCTYPE f [<!ENTITY x SYSTEM "file:///etc/passwd">]><feed><entry><property name="from" value="&x;"/></entry></feed>"""
    assert(GmailFilters.convert(xxe).isLeft)
  }
}
