package skereru.web

import io.github.ondeoma.scalactive.components.ComponentManager.*
import io.github.ondeoma.scalactive.routes.Router
import org.scalajs.dom

/**
 * キーボードのショートカット（Gmail に近いもの）. 画面ごとに handlers を登録し、離れるときに外す.
 * 入力欄・ダイアログ・モーダル（添付のプレビューなど）・修飾キー（Ctrl・⌘・Alt）のときは使わない.
 */
object Shortcuts {

  /** 説明（? で出す一覧）. */
  val help: List[(String, String)] = List(
    "c" -> "新しいメールを作成",
    "/" -> "検索",
    "j / k" -> "次・前のメール（一覧・メールを開いているとき）",
    "o / Enter" -> "開く",
    "x" -> "選ぶ（一覧）",
    "u" -> "一覧に戻る",
    "e" -> "アーカイブ",
    "#" -> "削除",
    "s" -> "スターを付ける・外す",
    "b" -> "スヌーズ",
    "r / a / f" -> "返信・全員に返信・転送（スレッド）",
    "g i / g s / g t" -> "受信トレイ・スター付き・送信済みへ",
    "?" -> "この一覧"
  )

  val showHelp: RV[Boolean] = RV(false)
  // 画面ごとの登録（新しいものが先頭）. 一覧の中に閲覧ペインを開いたときのように、画面が重なることがあるので、
  // 外すときは自分の登録だけを外し、下の画面の同じキーを生き返らせる
  private var layers: List[(Int, Map[String, () => Unit])] = Nil
  private var seq = 0
  private var pendingG = false

  /** 画面のショートカットを登録する（同じキーは後から登録したものが勝つ）. 外すための関数を返す. */
  def register(keys: (String, () => Unit)*): () => Unit = {
    seq += 1
    val id = seq
    layers = (id, keys.toMap) :: layers
    () => layers = layers.filterNot(_._1 == id)
  }

  private def handler(k: String): Option[() => Unit] = layers.iterator.flatMap(_._2.get(k)).nextOption()

  private def go(path: String): Unit = Router.go(path)

  /** モーダルが開いているか（Esc はモーダルを閉じるのに使うので、画面のショートカットに渡さない）. */
  private def modalOpen: Boolean = dom.document.querySelector(".modal-bg") != null

  def install(): Unit = dom.document.addEventListener(
    "keydown",
    (e: dom.KeyboardEvent) =>
      if (!e.ctrlKey && !e.metaKey && !e.altKey && !Dom.isTyping(e) && Dialog.current.v.isEmpty && !modalOpen) {
        val k = e.key
        if (pendingG) {
          pendingG = false
          k match {
            case "i" => e.preventDefault(); go("/mail/inbox")
            case "s" => e.preventDefault(); go("/starred")
            case "t" => e.preventDefault(); go("/mail/sent")
            case _ => ()
          }
        } else k match {
          case "?" => e.preventDefault(); showHelp := !showHelp.v
          case "Escape" if showHelp.v => showHelp := false
          case "g" => pendingG = true; dom.window.setTimeout(() => pendingG = false, 1500)
          case "c" => e.preventDefault(); Store.newMail()
          case "/" =>
            e.preventDefault()
            Option(dom.document.querySelector(".search input")).foreach(_.asInstanceOf[dom.HTMLInputElement].focus())
          case other => handler(other).foreach { f => e.preventDefault(); f() }
        }
      }
  )
}
