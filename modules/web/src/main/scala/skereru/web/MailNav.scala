package skereru.web

import io.github.ondeoma.scalactive.components.ComponentManager.*
import io.github.ondeoma.scalactive.routes.Router
import skereru.shared.*

import java.util.UUID
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

/**
 * 開いているメールから、一覧の並びで次（下の行）・前（上の行）のメールへ移る.
 * 並びは、一覧が読んだページをそのまま使う. ページの端まで来たときと、一覧を通らずに開いたとき
 * （通知・再読み込み）だけ、同じ条件のメールの ID をサーバーに聞く.
 */
object MailNav {

  /** 一覧の条件（メールボックスと検索）. */
  private case class Source(box: Option[UUID], q: String)

  /** 移る順番. pageIds は一覧に出ているページ、whole は一覧の全体が ids に入っているか. */
  private case class Order(source: Option[Source], ids: Vector[UUID], pageIds: Vector[UUID], whole: Boolean)

  private val order: RV[Order] = RV(Order(None, Vector.empty, Vector.empty, whole = false))

  /** 一覧を読んだ: その並びを覚える（下書きは作成の画面で開くので除く）. */
  def listed(box: Option[UUID], q: String, l: MessageListDto): Unit = {
    val src = Some(Source(box, q))
    val ids = l.items.filterNot(_.draft).map(_.id).toVector
    val old = order.v
    val open = ReadingPane.openId.flatMap(uuid)
    // 「未読」の検索などで、開いたメールが既読になって一覧から消えたときは、前の並びを使い続ける
    val keep = old.source == src && open.exists(id => old.ids.contains(id) && !ids.contains(id))
    order := (if (keep) old.copy(pageIds = ids) else Order(src, ids, ids, l.total <= l.items.size))
    open.foreach(id => ensure(id))
  }

  /** id の前後が分かるようにする. mailbox は、並びに無いメールのときに使うメールボックス. */
  def ensure(id: UUID, mailbox: Option[UUID] = None): Unit = {
    val o = order.v
    val i = o.ids.indexOf(id)
    if (i < 0) mailbox.foreach(b => fetch(Source(Some(b), ""), id))
    else if (!o.whole && (i == 0 || i == o.ids.size - 1)) o.source.foreach(fetch(_, id))
  }

  private def fetch(src: Source, id: UUID): Unit = {
    val asked = order.v
    // 前後のボタンが出ないだけなので、失敗しても知らせない
    Api.messageIds(src.box, src.q).foreach { r =>
      if ((order.v eq asked) && r.ids.contains(id)) order :=
        Order(Some(src), r.ids.toVector, asked.pageIds, whole = true)
    }
  }

  private def uuid(s: String): Option[UUID] = scala.util.Try(UUID.fromString(s)).toOption

  private def neighbor(o: Order, id: String, d: Int): Option[UUID] =
    uuid(id).map(o.ids.indexOf).filter(_ >= 0).flatMap(i => o.ids.lift(i + d))

  /** 次（d = 1）・前（d = -1）のメールがあるか. */
  def has(id: String, d: Int) = order.mapC(neighbor(_, id, d).isDefined)

  /** 次・前のメールを開く. 履歴は置き換える（「戻る」で一覧に戻れるように）. */
  def go(id: String, d: Int, pane: Boolean): Unit = {
    val o = order.v
    neighbor(o, id, d).foreach { to =>
      if (!pane) Router.replace(s"/m/$to")
      // 一覧に出ていないメールなら、一覧もそのページに変える
      else ReadingPane.open(
        to.toString,
        Option.when(o.whole && !o.pageIds.contains(to))(o.ids.indexOf(to) / Store.settings.v.pageSize + 1)
      )
    }
  }

}
