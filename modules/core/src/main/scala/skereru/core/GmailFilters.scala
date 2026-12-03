package skereru.core

import skereru.shared.*

/**
 * Gmail のフィルタ（設定 → フィルタとブロック中のアドレス → エクスポートの mailFilters.xml）を、振り分けの規則に置き換える。
 * 置き換えられない条件があった規則は、思ったより多くのメールに当たらないよう無効にして、notes に理由を書く。
 */
object GmailFilters {

  /** 1つのフィルタ（または、その「または」を分けた1つ）を置き換えた規則と、注意書き。 */
  final case class Converted(rule: FilterRuleReq, notes: List[String])

  /** 「または」で分ける規則の数の上限（それを超えるフィルタは置き換えない）。 */
  private val MaxSplit = 20

  /** XML を読んで、フィルタごとの値（name → value）の一覧にする。形が正しくなければ Left。 */
  def entries(xml: String): Either[String, List[Map[String, String]]] =
    scala.util.Try {
      val f = javax.xml.parsers.DocumentBuilderFactory.newInstance()
      // 外部の実体・DTD を読ませない（XXE の対策）
      f.setFeature("http://apache.org/xml/features/disallow-doctype-decl", true)
      f.setFeature(javax.xml.XMLConstants.FEATURE_SECURE_PROCESSING, true)
      f.setXIncludeAware(false)
      f.setExpandEntityReferences(false)
      f.setNamespaceAware(true)
      val doc = f.newDocumentBuilder().parse(new org.xml.sax.InputSource(new java.io.StringReader(xml)))
      val es = doc.getElementsByTagNameNS("*", "entry")
      (0 until es.getLength).toList.map { i =>
        val ps = es.item(i).asInstanceOf[org.w3c.dom.Element].getElementsByTagNameNS("*", "property")
        (0 until ps.getLength).toList.map { j =>
          val p = ps.item(j).asInstanceOf[org.w3c.dom.Element]
          p.getAttribute("name") -> p.getAttribute("value")
        }.toMap
      }
    }.toEither.left.map(_ => "Gmail のフィルタのファイル（mailFilters.xml）として読めません")

  /** XML を規則に置き換える。2つ目は置き換えなかったフィルタの数（条件か動作が残らなかったもの・分けると多すぎるもの）。 */
  def convert(xml: String): Either[String, (List[Converted], Int)] =
    entries(xml).map { es =>
      val cs = es.map(convertOne)
      (cs.flatten, cs.count(_.isEmpty))
    }

  // ---------------------------------------------------------------- 検索の書き方

  /** 1つの条件（field・op・value）か、置き換えられないもの（理由）。 */
  private type Term = Either[String, RuleConditionDto]

  /** 「かつ」で並ぶ項目。それぞれが「または」の候補を持つ（候補が1つなら、ふつうの条件）。 */
  private type Query = List[List[Term]]

  /** 引用符・括弧を区切りにして、語に分ける。 */
  private def tokens(s: String): List[String] = {
    val out = List.newBuilder[String]
    val sb = new StringBuilder
    var quoted = false
    def flush(): Unit = if sb.nonEmpty then { out += sb.toString; sb.clear() }
    s.foreach {
      case '"' =>
        if quoted then { out += "\"" + sb.toString; sb.clear() }
        else flush()
        quoted = !quoted
      case c if quoted => sb.append(c)
      case c if c.isWhitespace => flush()
      case c @ ('(' | ')' | '{' | '}') => flush(); out += c.toString
      case c => sb.append(c)
    }
    if quoted then out += "\"" + sb.toString else flush()
    out.result()
  }

  /** 1語を条件にする。field は欄の既定の対象、negate は「含まない」の欄か。 */
  private def term(word: String, field: String, negate: Boolean): Term = {
    val neg = word.startsWith("-") && word.length > 1
    val w = if neg then word.drop(1) else word
    val (f, v) = w.indexOf(':') match {
      case i if i > 0 && !w.startsWith("\"") =>
        w.take(i).toLowerCase match {
          case "from" => (Some(RuleField.From), w.drop(i + 1))
          case "to" | "cc" => (Some(RuleField.Recipient), w.drop(i + 1))
          case "subject" => (Some(RuleField.Subject), w.drop(i + 1))
          case "list" => (Some(RuleField.ListId), w.drop(i + 1))
          // ほかの検索演算子（has:・larger:・is:・category:・filename: など）は置き換えられない
          case op if op.forall(c => c.isLetter || c == '_') => (None, w)
          case _ => (Some(field), w)
        }
      case _ => (Some(field), w)
    }
    val value = v.stripPrefix("\"").trim
    f match {
      case None => Left(s"「$w」（Gmail の検索の書き方）は置き換えられません")
      case Some(_) if value.isEmpty => Left(s"「$word」は置き換えられません")
      case Some(fd) =>
        Right(RuleConditionDto(fd, if neg != negate then RuleOp.NotContains else RuleOp.Contains, value, None))
    }
  }

  /** 欄の値（「a OR b」「{a b}」「(a OR b) c」など）を、「かつ」と「または」の形にする。 */
  private def query(s: String, field: String, negate: Boolean): Query = {
    val items = List.newBuilder[List[Term]]
    var cur: List[Term] = Nil
    var pendingOr = false
    def push(alts: List[Term]): Unit =
      if pendingOr && cur.nonEmpty then { cur = cur ++ alts; pendingOr = false }
      else { if cur.nonEmpty then items += cur; cur = alts }
    var ts = tokens(s)
    while ts.nonEmpty do {
      ts match {
        case "OR" :: rest => pendingOr = true; ts = rest
        case "{" :: rest =>
          val (in, after) = rest.span(_ != "}")
          push(in.filterNot(_ == "OR").map(term(_, field, negate))); ts = after.drop(1)
        case "(" :: rest =>
          val (in, after) = rest.span(_ != ")")
          // 括弧の中が「a OR b OR c」だけなら「または」. それ以外（入れ子・「かつ」）は置き換えない
          val words = in.filterNot(_ == "OR")
          val simple = in.nonEmpty && in.indices.forall(i => (in(i) == "OR") == (i % 2 == 1)) && !in.contains("(")
          if simple then push(words.map(term(_, field, negate)))
          else push(List(Left(s"「(${in.mkString(" ")})」は置き換えられません")))
          ts = after.drop(1)
        case w :: rest => push(List(term(w, field, negate))); ts = rest
        case Nil => ()
      }
    }
    if cur.nonEmpty then items += cur
    // 「含まない」の欄の「a OR b」は「a も b も含まない」なので、「かつ」に並べ直す
    if negate then items.result().flatten.map(List(_)) else items.result()
  }

  // ---------------------------------------------------------------- 1つのフィルタ

  private def convertOne(p: Map[String, String]): List[Converted] = {
    def v(k: String) = p.get(k).map(_.trim).filter(_.nonEmpty)
    val q: Query =
      v("from").toList.flatMap(query(_, RuleField.From, false)) ++
        v("to").toList.flatMap(query(_, RuleField.Recipient, false)) ++
        v("subject").toList.flatMap(query(_, RuleField.Subject, false)) ++
        v("hasTheWord").toList.flatMap(query(_, RuleField.Body, false)) ++
        v("doesNotHaveTheWord").toList.flatMap(query(_, RuleField.Body, true))
    val dropped = q.flatten.collect { case Left(why) => why }
    // 置き換えられない候補を除いた「かつ」の項目（候補が残らない項目は除く）
    val items = q.map(_.collect { case Right(c) => c }).filter(_.nonEmpty)
    val condNotes =
      dropped ++
        Option.when(v("hasAttachment").contains("true"))("「添付ファイルあり」の条件は置き換えられません") ++
        Option.when(v("size").isDefined)("大きさの条件は置き換えられません") ++
        Option.when(items.flatten.exists(c => c.field == RuleField.Body && c.op == RuleOp.Contains))(
          "「含む」は、skereru では本文だけを探します（Gmail は件名なども探します）"
        )

    val label = v("label").map(MailImport.folderName(_, '/'))
    val archive = v("shouldArchive").contains("true")
    val forward = v("forwardTo")
    val actions =
      label.orElse(Option.when(archive)("Archive")).map(n => RuleActionDto(RuleAction.Move, Some(n))).toList ++
        Option.when(v("shouldMarkAsRead").contains("true"))(RuleActionDto(RuleAction.MarkRead, None)) ++
        Option.when(v("shouldStar").contains("true"))(RuleActionDto(RuleAction.Flag, None)) ++
        Option.when(v("shouldTrash").contains("true"))(RuleActionDto(RuleAction.Delete, None)) ++
        Option.when(v("shouldNeverSpam").contains("true"))(RuleActionDto(RuleAction.NotSpam, None)) ++
        forward.map(a => RuleActionDto(RuleAction.Forward, Some(a)))
    val actNotes =
      Option.when(label.isDefined && !archive)(
        "Gmail ではラベルを付けても受信トレイに残りましたが、skereru ではフォルダへ移します"
      ) ++
        Option.when(forward.isDefined)("転送先が正しいか確かめてから、規則を有効にしてください") ++
        Option.when(
          v("shouldAlwaysMarkAsImportant").isDefined || v("shouldNeverMarkAsImportant").isDefined ||
            v("smartLabelToApply").isDefined
        )("「重要」・カテゴリの動作は置き換えられません")

    if items.isEmpty || actions.isEmpty || items.map(_.size).product > MaxSplit then Nil
    else {
      val combos =
        items.foldLeft(List(List.empty[RuleConditionDto]))((acc, alts) => for { a <- acc; c <- alts } yield a :+ c)
      val notes =
        (condNotes ++ actNotes ++
          Option.when(combos.size > 1)(s"「または」の条件を ${combos.size} 個の規則に分けました")).distinct
      // 条件を落とした規則は当たる範囲が広がるので、転送する規則は確かめるまで、無効にしておく
      val enabled = dropped.isEmpty && !condNotes.exists(_.contains("置き換えられません")) && forward.isEmpty
      combos.map { cs =>
        val name =
          ("Gmail: " + cs.map(c => s"${RuleField.label(c.field)}${RuleOp.label(c.op)}「${c.value}」").mkString("・"))
            .take(80)
        Converted(FilterRuleReq(name, enabled, matchAll = true, cs, actions), notes)
      }
    }
  }
}
