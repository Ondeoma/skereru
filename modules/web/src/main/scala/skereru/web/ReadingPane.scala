package skereru.web

import io.github.ondeoma.scalactive.components.ComponentManager.*
import io.github.ondeoma.scalactive.routes.Router
import org.scalajs.dom

/**
 * 閲覧ペイン: 一覧で選んだメールを右側に開く. 開いているメールは URL の ?open=<id> で表す
 * （再読み込み・戻る・進むでも同じものが開く）.
 * 閉じたときに同じ一覧の履歴が 2 つ並ばないよう、ペインが閉じた状態から開いたときだけ履歴を積み、
 * ほかのメールに切り替えるときは置き換える.
 */
object ReadingPane {

  /** ペインを使える画面の幅か（狭い画面では、これまでどおりメールの画面に移る）. */
  val wide: RV[Boolean] = {
    val mq = dom.window.matchMedia("(min-width: 960px)")
    val rv = RV(mq.matches)
    mq.addEventListener("change", (_: dom.Event) => rv := mq.matches)
    rv
  }

  /** ペインを開いて積んだ履歴の URL（今もその履歴にいるなら、閉じるときは戻る操作で消す）. */
  private var pushedAt: Option[String] = None

  /** 設定でペインを使うようにしていて、画面が広いか. */
  def enabled: Boolean = Store.settings.v.readingPane && wide.v

  /**
   * 今の URL のクエリの値. Router.href を監視した処理の中では Router.query がまだ前の値のことがあるので、
   * location から直接読む.
   */
  def param(name: String): Option[String] =
    Option(new dom.URLSearchParams(dom.window.location.search).get(name)).filter(_.nonEmpty)

  /** 開いているメール（URL の ?open=）. */
  def openId: Option[String] = param("open")

  /** 今の URL（パスとクエリ）. */
  def here(): String = {
    val u = new dom.URL(dom.window.location.href)
    u.pathname + u.search
  }

  /** page: 一覧も別のページに変えるとき、そのページ（1 から）. */
  def open(id: String, page: Option[Int] = None): Unit = {
    val at = page.fold(here())(n => Router.withQuery(here(), "page" -> Option.when(n > 1)(n.toString)))
    val url = Router.withQuery(at, "open" -> Some(id))
    if (openId.isDefined) {
      val same = pushedAt.contains(here())
      Router.replace(url)
      pushedAt = if (same) Some(here()) else None
    } else {
      Router.go(url)
      pushedAt = Some(here())
    }
  }

  def close(): Unit = if (openId.isDefined) {
    if (pushedAt.contains(here())) { pushedAt = None; dom.window.history.back() }
    else Router.replace(Router.withQuery(here(), "open" -> None))
  }

}
