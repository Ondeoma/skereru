package skereru.core

import java.text.Normalizer

/** よく似たドメインの種類。 */
enum LookalikeKind(val label: String) {

  /** 見た目の似た文字に置き換えたもの（キリル文字の а、数字の 0 と o、rn と m など） */
  case Homoglyph extends LookalikeKind("見た目の似た文字")

  /** 1 文字だけ違うもの（足す・消す・置き換える・隣と入れ替える） */
  case Typo extends LookalikeKind("1 文字違い")

  /** 名前は同じで、末尾（.co.jp と .com など）だけ違うもの */
  case OtherSuffix extends LookalikeKind("末尾だけ違う")
}

final case class LookalikeMatch(domain: String, target: String, kind: LookalikeKind)

/**
 * 守るドメイン（自分たちのドメイン・取引先など）によく似たドメインの検出（フィッシングの手口）。
 * どちらも組織ドメイン（[[OrgDomain]]）にしてから比べる。守るドメインそのものは似たものとしない。
 */
object Lookalike {

  // 見た目がラテン文字に似ている文字（キリル文字・ギリシャ文字・全角などは NFKC で先に寄せる）
  private val Confusables: Map[Char, Char] = Map(
    'а' -> 'a',
    'е' -> 'e',
    'о' -> 'o',
    'р' -> 'p',
    'с' -> 'c',
    'у' -> 'y',
    'х' -> 'x',
    'і' -> 'i',
    'ј' -> 'j',
    'ԁ' -> 'd',
    'һ' -> 'h',
    'ѕ' -> 's',
    'ԛ' -> 'q',
    'ԝ' -> 'w',
    'к' -> 'k',
    'м' -> 'm',
    'н' -> 'h',
    'т' -> 't',
    'в' -> 'b',
    'ο' -> 'o',
    'α' -> 'a',
    'ν' -> 'v',
    'ι' -> 'i',
    'κ' -> 'k',
    'τ' -> 't',
    'ρ' -> 'p',
    'ε' -> 'e',
    'υ' -> 'u',
    'χ' -> 'x',
    '0' -> 'o',
    '1' -> 'l',
    'i' -> 'l',
    'ı' -> 'l'
  )

  /** 見た目で区別しにくいものを同じ形にした文字列（比べるためだけに使う）。 */
  def skeleton(s: String): String = {
    val u = scala.util.Try(java.net.IDN.toUnicode(s, java.net.IDN.ALLOW_UNASSIGNED)).getOrElse(s)
    val n = Normalizer.normalize(u, Normalizer.Form.NFKC).toLowerCase
    n.map(c => Confusables.getOrElse(c, c)).replace("rn", "m").replace("vv", "w").replace("cl", "d").replace("-", "")
  }

  /** 名前の部分（組織ドメインの先頭のラベル）と、残り（公開接尾辞）。 */
  private def split(org: String): (String, String) = org.indexOf('.') match {
    case -1 => (org, "")
    case i => (org.take(i), org.drop(i + 1))
  }

  /** 制限つきのダメラウ・レーベンシュタイン距離（隣どうしの入れ替えを 1 と数える）。 */
  def distance(a: String, b: String): Int = {
    val d = Array.ofDim[Int](a.length + 1, b.length + 1)
    for i <- 0 to a.length do d(i)(0) = i
    for j <- 0 to b.length do d(0)(j) = j
    for i <- 1 to a.length; j <- 1 to b.length do {
      val cost = if a(i - 1) == b(j - 1) then 0 else 1
      d(i)(j) = math.min(math.min(d(i - 1)(j) + 1, d(i)(j - 1) + 1), d(i - 1)(j - 1) + cost)
      if i > 1 && j > 1 && a(i - 1) == b(j - 2) && a(i - 2) == b(j - 1) then
        d(i)(j) = math.min(d(i)(j), d(i - 2)(j - 2) + 1)
    }
    d(a.length)(b.length)
  }

  /** domain が守るドメインのどれかによく似ていれば、その中身。 */
  def find(domain: String, protectedDomains: Set[String]): Option[LookalikeMatch] = {
    val org = OrgDomain.of(scala.util.Try(java.net.IDN.toASCII(domain)).getOrElse(domain))
    val targets = protectedDomains.map(d => OrgDomain.of(scala.util.Try(java.net.IDN.toASCII(d)).getOrElse(d)))
    if org.isEmpty || targets.contains(org) then None
    else {
      val (name, suffix) = split(org)
      val sk = skeleton(org)
      targets.iterator.flatMap { t =>
        val (tn, ts) = split(t)
        if skeleton(t) == sk then Some(LookalikeMatch(org, t, LookalikeKind.Homoglyph))
        // 短い名前は 1 文字違いの別の会社がいくらでもあるので、5 文字以上だけ
        else if ts == suffix && tn.length >= 5 && distance(name, tn) == 1 then
          Some(LookalikeMatch(org, t, LookalikeKind.Typo))
        else if tn.length >= 4 && skeleton(tn) == skeleton(name) && ts != suffix then
          Some(LookalikeMatch(org, t, LookalikeKind.OtherSuffix))
        else None
      }.nextOption()
    }
  }
}
