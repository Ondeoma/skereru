<script lang="scala">
import skereru.web.*
import io.circe.syntax.*
import skereru.shared.*

import java.util.UUID
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

// IMAP の定期的な同期. 設定の「取り込み・書き出し」に、IMAP の取り込みの下に置く.
case class Props()

case class State(syncs: RV[List[ImapSyncDto]] = RV(Nil),
                 host: RV[String] = RV("imap.gmail.com"),
                 port: RV[String] = RV("993"),
                 user: RV[String] = RV(""),
                 pass: RV[String] = RV(""),
                 interval: RV[String] = RV(ImapSync.DefaultInterval.toString),
                 busy: ActionState,
                 // 編集中の同期（値ごとに RV に持つ）
                 editId: RV[Option[UUID]] = RV(None),
                 editSource: RV[String] = RV(""),
                 editInterval: RV[String] = RV(""),
                 editEnabled: RV[Boolean] = RV(true),
                 editPass: RV[String] = RV(""),
                 saving: ActionState)

def initState(props: Props) = State(busy = useAction(), saving = useAction())

def mounted(s: State, props: Props): Unit = {
  load(s)
  // 同期の結果（最後の同期・取り込んだ数）を、開いている間ときどき読み直す
  useInterval(30000)(load(s))
  ()
}

def load(s: State): Unit = Api.get[List[ImapSyncDto]]("/api/imap-syncs").foreach(s.syncs := _)

val intervalOpts: List[Opt] = ImapSync.Intervals.map(m => Opt(m.toString, ImapSync.intervalLabel(m)))

def status(x: ImapSyncDto): String =
  if (!x.enabled) "停止中" else x.lastRunAt.fold("最初の同期を待っています")(t => s"最後の同期 ${Fmt.dateTime(t)}・${x.lastImported} 件")

def create(s: State): Unit =
  if (s.host.v.trim.isEmpty || s.user.v.trim.isEmpty || s.pass.v.isEmpty) Dialog.alert("サーバー・メールアドレス・パスワードを入力してください")
  else {
    val r = ImapSyncReq(s.host.v.trim, s.port.v.toIntOption.getOrElse(993), s.user.v.trim, s.pass.v,
      s.interval.v.toIntOption.getOrElse(ImapSync.DefaultInterval))
    s.busy.run(Api.post[ImapSyncDto]("/api/imap-syncs", r.asJson)).onComplete {
      case scala.util.Success(_) =>
        s.pass := ""
        Toasts.show("同期を始めました。すぐに直近のメールを取り込みます")
        load(s)
      case scala.util.Failure(e) => Toasts.error(e)
    }
  }

def edit(s: State, x: ImapSyncDto): Unit = {
  s.editId := Some(x.id)
  s.editSource := x.source
  s.editInterval := x.intervalMinutes.toString
  s.editEnabled := x.enabled
  s.editPass := ""
}

def save(s: State): Unit = s.editId.v.foreach { id =>
  val r = ImapSyncUpdateReq(s.editInterval.v.toIntOption, Some(s.editEnabled.v), Option(s.editPass.v).filter(_.nonEmpty))
  s.saving.run(Api.put[ImapSyncDto](s"/api/imap-syncs/$id", r.asJson)).onComplete {
    case scala.util.Success(_) => s.editId := None; Toasts.show("同期の設定を保存しました"); load(s)
    case scala.util.Failure(e) => Toasts.error(e)
  }
}

def runNow(s: State, x: ImapSyncDto): Unit =
  Toasts.report(Api.post[UpdatedDto](s"/api/imap-syncs/${x.id}/run")) { _ => Toasts.show("まもなく同期します"); load(s) }

def remove(s: State, x: ImapSyncDto): Unit =
  Dialog.confirm(s"「${x.source}」の同期をやめますか？（預かったパスワードを消します。取り込んだメールはそのまま残ります）", "やめる") {
    Toasts.report(Api.delete(s"/api/imap-syncs/${x.id}"))(_ => load(s))
  }

def editing(s: State) = s.editId.mapC(_.isDefined)
</script>

<template>
  <section class="panel">
    <h2>定期的に同期する（IMAP）</h2>
    <p class="muted small">ほかのメールサービスのすべてのフォルダから、直近 1 日のメールを、決めた間隔で取り込みます。取り込むだけで、取り込み元のメールは変わりません（既読にもなりません）。
      取り込み元で消したり既読にしたりしても、こちらには反映しません。一度取り込んだメールは、こちらで移したり消したりしても、取り込み直しません。
      同期を続けるため、パスワードは暗号化して預かり続けます（同期をやめると消します）。Gmail では、アプリ パスワードを使ってください。</p>
    <form class="stack-form" @submit.prevent="create(s)">
      <div class="row">
        <label class="grow">サーバー<input type="text" v-model="s.host" placeholder="imap.gmail.com" autocomplete="off"></label>
        <label>ポート<Combo :bind="Some(s.port)" :options='Opt.of(List("993" -> "993（SSL/TLS）", "143" -> "143（STARTTLS）"))' /></label>
      </div>
      <div class="row">
        <label class="grow">メールアドレス（ユーザー名）<input type="email" v-model="s.user" placeholder="you@gmail.com" autocomplete="off"></label>
        <label class="grow">パスワード（アプリ パスワード）<input type="password" v-model="s.pass" autocomplete="new-password"></label>
        <label>間隔<Combo :bind="Some(s.interval)" :options="intervalOpts" /></label>
      </div>
      <button type="submit" class="primary" :disabled="s.busy.busy">{{ if (s.busy.busy.v) "ログインを確かめています…" else "同期を始める" }}</button>
    </form>

    <table class="list">
      <thead><tr><th>同期元</th><th>間隔</th><th>状態</th><th></th></tr></thead>
      <tbody>
        <tr v-for="x in s.syncs" :key="x.id">
          <td>{{ x.source }}<div v-if="x.lastError.isDefined" class="small err">同期できませんでした: {{ x.lastError.getOrElse("") }}</div></td>
          <td class="small">{{ ImapSync.intervalLabel(x.intervalMinutes) }}</td>
          <td class="small">{{ status(x) }}</td>
          <td class="nowrap">
            <button class="small" :disabled="!x.enabled" @click="runNow(s, x)">今すぐ同期</button>
            <button class="small" @click="edit(s, x)">編集</button>
            <button class="danger small" @click="remove(s, x)">やめる</button>
          </td>
        </tr>
        <tr v-if="s.syncs.mapC(_.isEmpty)"><td colspan="4" class="muted">同期はありません</td></tr>
      </tbody>
    </table>
    <p class="muted small">同期に {{ ImapSync.MaxFailures }} 回続けて失敗すると、止めます（パスワードを変えたときなど）。編集でパスワードを入れ直すか、有効にし直すと再開します。</p>

    <Modal v-if="editing(s)" :onClose="_ => s.editId := None">
      <h2>同期の設定</h2>
      <p class="small">{{ s.editSource }}</p>
      <div class="field"><span>間隔</span><Combo :bind="Some(s.editInterval)" :options="intervalOpts" /></div>
      <label class="row"><input type="checkbox" v-model="s.editEnabled"> 有効</label>
      <label class="field"><span>パスワード（変えるときだけ）</span><input type="password" v-model="s.editPass" autocomplete="new-password"></label>
      <div class="actions">
        <button @click="s.editId := None">閉じる</button>
        <button class="primary" :disabled="s.saving.busy" @click="save(s)">保存</button>
      </div>
    </Modal>
  </section>
</template>

<style scoped>
.nowrap { white-space: nowrap; }
.err { color: var(--danger); }

</style>
