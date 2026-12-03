package skereru.web

import org.scalajs.dom

/**
 * サイドバー（フォルダの一覧）の幅. サイドバーの右の境目をドラッグして変え、この端末に覚える（ダブルクリックで元に戻す）.
 * 幅は CSS の変数 --side-w にする.
 */
object SideWidth {
  private val Key = "sideWidth"
  val Default = 248
  private val Min = 180
  private val Max = 520

  private def clamp(w: Double): Int = math.max(Min, math.min(Max, math.round(w).toInt))

  private def show(w: Int): Unit =
    dom.document.documentElement.asInstanceOf[dom.HTMLElement].style.setProperty("--side-w", s"${w}px")

  /** 覚えておいた幅にする（起動したとき）. */
  def apply(): Unit = show(clamp(Prefs.get(Key, "").toDoubleOption.getOrElse(Default.toDouble)))

  def reset(): Unit = { show(Default); Prefs.set(Key, Default.toString) }

  /** 境目を押した. 離すまで、動かした分だけ幅を変える（マウス・指のどちらでも）. */
  def start(e: dom.Event): Unit = {
    val p = e.asInstanceOf[dom.PointerEvent]
    if (p.button == 0) {
      p.preventDefault()
      val grip = p.currentTarget.asInstanceOf[dom.HTMLElement]
      val side = Option(grip.previousElementSibling).map(_.getBoundingClientRect().width).getOrElse(Default.toDouble)
      val x0 = p.clientX
      var w = clamp(side)
      grip.asInstanceOf[scala.scalajs.js.Dynamic].setPointerCapture(p.pointerId) // 境目の外まで動かしても受け取る
      dom.document.body.classList.add("resizing")
      lazy val move: scala.scalajs.js.Function1[dom.PointerEvent, Unit] = (m: dom.PointerEvent) => {
        w = clamp(side + m.clientX - x0); show(w)
      }
      lazy val up: scala.scalajs.js.Function1[dom.PointerEvent, Unit] = (_: dom.PointerEvent) => {
        grip.removeEventListener("pointermove", move)
        grip.removeEventListener("pointerup", up)
        grip.removeEventListener("pointercancel", up)
        dom.document.body.classList.remove("resizing")
        Prefs.set(Key, w.toString)
      }
      grip.addEventListener("pointermove", move)
      grip.addEventListener("pointerup", up)
      grip.addEventListener("pointercancel", up)
    }
  }
}
