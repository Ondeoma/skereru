<script lang="scala">
import skereru.web.*
import org.scalajs.dom
import skereru.shared.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

// 詳しい条件で探すパネル（検索欄の右のボタンで開く）. 開いたときは検索欄の条件を欄に入れ、欄を変えると検索欄の文字も変わる

case class State(from: RV[String] = RV(""),
                 to: RV[String] = RV(""),
                 subject: RV[String] = RV(""),
                 words: RV[String] = RV(""),
                 exclude: RV[String] = RV(""),
                 // 期間: "" 指定なし・today・7d など newer_than の値・older1y・range（after〜end）
                 period: RV[String] = RV(""),
                 after: RV[String] = RV(""),
                 end: RV[String] = RV(""),
                 sizeOp: RV[String] = RV("larger"),
                 size: RV[String] = RV(""),
                 unit: RV[String] = RV("M"),
                 where: RV[String] = RV(""),
                 read: RV[String] = RV(""),
                 star: RV[String] = RV(""),
                 attach: RV[Boolean] = RV(false),
                 snoozed: RV[Boolean] = RV(false),
                 // 差出人・宛先の候補（アドレス帳）
                 suggest: RV[List[ContactDto]] = RV(Nil))

val newerOpts: List[(String, String)] = List("1d" -> "1 日以内", "7d" -> "1 週間以内", "30d" -> "1 か月以内", "3m" -> "3 か月以内", "1y" -> "1 年以内")
val periodOpts: List[(String, String)] =
  List("" -> "指定しない", "today" -> "今日") ++ newerOpts ++ List("older1y" -> "1 年より前", "range" -> "期間を指定")

/** 検索の条件を欄に入れる. */
def initState() = {
  val q = SearchQuery.parse(Search.text.v)
  val s = State()
  s.from := q.from.mkString(" "); s.to := q.to.mkString(" "); s.subject := q.subject.mkString(" ")
  s.words := q.words.map(SearchQuery.quote).mkString(" "); s.exclude := q.exclude.map(SearchQuery.quote).mkString(" ")
  s.period := {
    if (q.newerThan.exists(v => newerOpts.exists(_._1 == v))) q.newerThan.get
    else if (q.olderThan.contains("1y")) "older1y"
    else if (q.after.contains(Search.today()) && q.before.isEmpty) "today"
    else if (q.after.isDefined || q.before.isDefined) "range"
    else ""
  }
  s.after := q.after.getOrElse(""); s.end := q.before.map(Search.shift(_, -1)).getOrElse("")
  q.larger.orElse(q.smaller).foreach { v =>
    s.sizeOp := (if (q.larger.isDefined) "larger" else "smaller")
    val u = v.lastOption.filter(c => "KMG".contains(c))
    s.size := u.fold(v)(_ => v.dropRight(1)); s.unit := u.fold("")(_.toString)
  }
  s.where := q.in.getOrElse("")
  s.read := q.unread.map(u => if (u) "unread" else "read").getOrElse("")
  s.star := q.starred.map(x => if (x) "starred" else "unstarred").getOrElse("")
  s.attach := q.hasAttachment.contains(true); s.snoozed := q.snoozed.contains(true)
  s
}

/** 欄から検索の条件を作る. */
def build(s: State): SearchQuery = {
  def one(v: String) = Option(v.trim).filter(_.nonEmpty).toList
  def opt(v: String) = Option(v.trim).filter(_.nonEmpty)
  val p = s.period.v
  SearchQuery(
    words = SearchQuery.tokens(s.words.v),
    exclude = SearchQuery.tokens(s.exclude.v).map(_.stripPrefix("-")).filter(_.nonEmpty),
    from = one(s.from.v), to = one(s.to.v), subject = one(s.subject.v),
    hasAttachment = Option.when(s.attach.v)(true),
    unread = s.read.v match { case "unread" => Some(true); case "read" => Some(false); case _ => None },
    starred = s.star.v match { case "starred" => Some(true); case "unstarred" => Some(false); case _ => None },
    snoozed = Option.when(s.snoozed.v)(true),
    in = opt(s.where.v),
    after = if (p == "today") Some(Search.today()) else if (p == "range") opt(s.after.v).flatMap(SearchQuery.normalizeDate) else None,
    before = if (p == "range") opt(s.end.v).flatMap(SearchQuery.normalizeDate).map(Search.shift(_, 1)) else None,
    newerThan = Option.when(newerOpts.exists(_._1 == p))(p),
    olderThan = Option.when(p == "older1y")("1y"),
    larger = Option.when(s.sizeOp.v == "larger")(s.size.v.trim).filter(v => SearchQuery.bytes(v).isDefined).map(_ + s.unit.v),
    smaller = Option.when(s.sizeOp.v == "smaller")(s.size.v.trim).filter(v => SearchQuery.bytes(v).isDefined).map(_ + s.unit.v)
  )
}

def query(s: State) = computed { build(s).render }

def mounted(s: State): Unit = {
  // 欄を変えたら、検索欄の文字も変える
  watch(query(s), false)((_, q) => Search.text := q)
  Option(dom.document.querySelector(".sp input")).foreach(_.asInstanceOf[dom.HTMLInputElement].focus())
}

/** 差出人・宛先の欄の候補をアドレス帳から読む. */
def lookup(s: State, v: String): Unit =
  if (v.trim.length >= 1) Api.contacts(v.trim).foreach(l => s.suggest := l.take(8)) else s.suggest := Nil

def whereOpts = Store.mailboxes.mapC { bs =>
  List("" -> "すべてのメール（ゴミ箱・迷惑メールを除く）", SearchQuery.Anywhere -> "ゴミ箱・迷惑メールも含める") ++
    bs.map(b => Store.boxLabel(b) -> Store.boxLabel(b))
}
def isRange(s: State) = s.period.mapC(_ == "range")
def hasQuery(s: State) = query(s).mapC(_.nonEmpty)
def noQuery(s: State) = query(s).mapC(_.isEmpty)
def clear(s: State): Unit = {
  List(s.from, s.to, s.subject, s.words, s.exclude, s.period, s.after, s.end, s.size, s.where, s.read, s.star).foreach(_ := "")
  s.attach := false; s.snoozed := false
}
def label(c: ContactDto): String = c.name.fold(c.address)(n => s"$n <${c.address}>")
</script>

<template>
  <form class="sp" @submit.prevent="Search.go(query(s).v)" @keydown="if (event.asInstanceOf[dom.KeyboardEvent].key == &quot;Escape&quot;) Search.panel := false">
    <datalist id="sp-contacts">
      <option v-for="c in s.suggest" :key="c.address" :value="c.address">{{ label(c) }}</option>
    </datalist>
    <label class="f"><span>差出人</span><input v-model="s.from" list="sp-contacts" autocomplete="off" placeholder="名前・アドレスの一部" @input="lookup(s, s.from.v)"></label>
    <label class="f"><span>宛先</span><input v-model="s.to" list="sp-contacts" autocomplete="off" placeholder="To・Cc に含む" @input="lookup(s, s.to.v)"></label>
    <label class="f"><span>件名</span><input v-model="s.subject"></label>
    <label class="f"><span>含む</span><input v-model="s.words" placeholder="本文・件名・差出人のどこかに含む語（空白で区切るとすべてを含む）"></label>
    <label class="f"><span>含まない</span><input v-model="s.exclude" placeholder="この語を含むメールを除く"></label>
    <div class="f"><span>期間</span>
      <div class="row2">
        <Combo :bind="Some(s.period)" :options="Opt.of(periodOpts)" />
        <template v-if="isRange(s)">
          <input type="date" v-model="s.after" title="この日から"><span class="muted">〜</span><input type="date" v-model="s.end" title="この日まで（この日を含む）">
        </template>
      </div>
    </div>
    <div class="f"><span>サイズ</span>
      <div class="row2">
        <Combo :bind="Some(s.sizeOp)" :options='Opt.of(List("larger" -> "次より大きい", "smaller" -> "次より小さい"))' />
        <input class="num" v-model="s.size" inputmode="decimal" placeholder="例: 5">
        <Combo :bind="Some(s.unit)" :options='Opt.of(List("K" -> "KB", "M" -> "MB", "G" -> "GB"))' />
      </div>
    </div>
    <div class="f"><span>場所</span><Combo :bind="Some(s.where)" :options="Opt.of(whereOpts.v)" /></div>
    <div class="f"><span>状態</span>
      <div class="row2">
        <Combo :bind="Some(s.read)" :options='Opt.of(List("" -> "既読・未読とも", "unread" -> "未読だけ", "read" -> "既読だけ"))' />
        <Combo :bind="Some(s.star)" :options='Opt.of(List("" -> "スターの有無を問わない", "starred" -> "スター付き", "unstarred" -> "スターなし"))' />
      </div>
    </div>
    <div class="checks">
      <label><input type="checkbox" v-model="s.attach"> 添付ファイルあり</label>
      <label><input type="checkbox" v-model="s.snoozed"> スヌーズ中</label>
    </div>
    <div class="preview"><span class="muted small">検索欄の書き方:</span> <code>{{ query(s) }}</code><span v-if="noQuery(s)" class="muted small">（条件なし）</span></div>
    <div class="btns">
      <button type="button" class="ghost" @click="clear(s)">クリア</button>
      <span class="grow"></span>
      <button type="button" class="ghost" :disabled="noQuery(s)" title="この条件をサイドバーに保存して、いつでも同じ検索ができるようにする" @click="Search.save(query(s).v)">この検索を保存</button>
      <button type="button" class="ghost" :disabled="noQuery(s)" title="この条件に合うメールを、届いたときに自動で振り分ける規則を作る" @click="Search.toFilter(query(s).v)">振り分けを作成</button>
      <button type="submit" class="primary">検索</button>
    </div>
  </form>
</template>

<style scoped>
.sp { position: absolute; top: calc(100% + 4px); left: 0; right: 0; z-index: 300; background: var(--surface); border: 1px solid var(--line); border-radius: 10px;
  box-shadow: var(--shadow); padding: 1rem 1.2rem .9rem; display: flex; flex-direction: column; gap: .55rem; max-height: calc(100vh - var(--header) - 1rem); overflow-y: auto; }
.f { display: grid; grid-template-columns: 6rem 1fr; align-items: center; gap: .8rem; }
.f > span { color: var(--muted); font-size: .88rem; }
.f input { width: 100%; }
.row2 { display: flex; align-items: center; gap: .5rem; flex-wrap: wrap; }
.row2 input[type="date"] { width: auto; }
.num { width: 6rem !important; }
.checks { display: flex; gap: 1.4rem; padding-left: 6.8rem; font-size: .9rem; }
.checks label { display: inline-flex; align-items: center; gap: .35rem; }
.preview { padding-left: 6.8rem; overflow-wrap: anywhere; }
.preview code { font-size: .82rem; }
.btns { display: flex; align-items: center; gap: .4rem; margin-top: .3rem; flex-wrap: wrap; }
.grow { flex: 1; }
@media (max-width: 720px) {
  .f { grid-template-columns: 1fr; gap: .2rem; }
  .checks, .preview { padding-left: 0; }
}
</style>
