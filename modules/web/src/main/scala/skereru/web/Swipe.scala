package skereru.web

import org.scalajs.dom

import scala.scalajs.js

/**
 * 一覧の行を指で左右にスワイプして操作する（スマホ）.
 *
 * 行（.row）を指の動きに合わせて横にずらし、下に敷いた枠（.swipe）に操作の色と名前を見せる. 行の幅の一定の割合を越えて離すと、
 * 行を画面の外まで流してから操作を呼ぶ. 縦の動きはブラウザのスクロールに任せる（行に touch-action: pan-y を付けておく）.
 * マウス・ペンでは何もしない（PC ではボタン・キーボードで操作する）.
 */
object Swipe {

  /** 操作が決まる、行の幅に対する割合. */
  private val Arm = 0.35

  /** 横の動きとみなすまでの距離（px）. それまでに縦に大きく動いたら、スワイプにしない. */
  private val Slop = 10.0

  /** 操作の後に行を戻すまでの時間（ms）. 一覧の読み直しで行が消えなかったとき（失敗・元に戻す）に、行が隠れたままにならないように. */
  private val Restore = 1500

  /** 最後にスワイプを終えた時刻. 指を離したときの click で、メールを開かないために使う. */
  private var endedAt = 0.0

  /** スワイプを終えた直後か（行の click で、メールを開かないようにする）. */
  def justSwiped(): Boolean = js.Date.now() - endedAt < 400

  /** 行を押した. left は左へ、right は右へスワイプしたときの操作（None の向きには動かさない）. */
  def start(e: dom.Event, left: Option[() => Unit], right: Option[() => Unit]): Unit = {
    val p = e.asInstanceOf[dom.PointerEvent]
    if (p.pointerType == "touch" && p.isPrimary) {
      val row = p.currentTarget.asInstanceOf[dom.HTMLElement]
      val frame = row.parentElement
      val x0 = p.clientX
      val y0 = p.clientY
      var dx = 0.0
      // None: まだ決まっていない. Some(true): 横のスワイプ. Some(false): 縦（スクロール）なので何もしない
      var horizontal: Option[Boolean] = None
      def width = math.max(1.0, row.getBoundingClientRect().width)
      def armed = math.abs(dx) >= width * Arm
      def action = if (dx > 0) right else left

      def show(): Unit = {
        row.style.transform = s"translateX(${dx}px)"
        frame.setAttribute("data-dir", if (dx > 0) "right" else if (dx < 0) "left" else "")
        frame.classList.toggle("armed", armed)
      }
      def slide(to: Double, done: () => Unit): Unit = {
        row.style.transition = "transform .18s ease-out"
        row.style.transform = s"translateX(${to}px)"
        dom.window.setTimeout(() => { row.style.transition = ""; done() }, 180)
      }
      def reset(): Unit = {
        row.style.transform = ""
        frame.removeAttribute("data-dir")
        frame.classList.remove("armed")
      }

      lazy val move: js.Function1[dom.PointerEvent, Unit] = (m: dom.PointerEvent) => {
        val mx = m.clientX - x0
        val my = m.clientY - y0
        if (horizontal.isEmpty && math.hypot(mx, my) >= Slop) horizontal = Some(math.abs(mx) > math.abs(my))
        if (horizontal.contains(true)) {
          // 操作のない向きには動かさない
          dx = if ((mx > 0 && right.isEmpty) || (mx < 0 && left.isEmpty)) 0 else mx
          show()
        }
      }
      lazy val up: js.Function1[dom.PointerEvent, Unit] = (u: dom.PointerEvent) => {
        row.removeEventListener("pointermove", move)
        row.removeEventListener("pointerup", up)
        row.removeEventListener("pointercancel", up)
        if (horizontal.contains(true)) {
          endedAt = js.Date.now()
          action.filter(_ => armed && u.`type` == "pointerup") match {
            case Some(f) =>
              slide(math.signum(dx) * width, () => { f(); dom.window.setTimeout(() => reset(), Restore) })
            case None => slide(0, () => reset())
          }
        }
      }
      row.addEventListener("pointermove", move)
      row.addEventListener("pointerup", up)
      row.addEventListener("pointercancel", up)
    }
  }
}
