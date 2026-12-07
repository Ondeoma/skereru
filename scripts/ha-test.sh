#!/usr/bin/env bash
# 複数台の構成（scripts/ha-up.sh）の試験: ノードを止めながら、下書き（メッセージ）の作成・読み出しが続けられるか（流れは lib.sh の ha_check）.
# 加えて、SMTP（MX・submission）で受けたメールを、IMAP・POP3 で読めるか（どのノードに当たってもよいか. scripts/ha-test.py）を確かめる
set -euo pipefail
cd "$(dirname "$0")/.."
source scripts/lib.sh
ha_prepare() {
  # 自動でアカウントを作るドメインを作り、そのドメインの利用者としてログインし直す（メールボックスはログインの時に作られる. 利用者は名前で決まるので、名前もドメインごとに変える）
  DOM="ha$(date +%H%M%S).test"
  ha_api POST /api/admin/domains "{\"name\":\"$DOM\",\"autoProvision\":true}" >/dev/null
  curl -sf -c "$HA_COOKIE" -X POST -H 'Content-Type: application/json' \
    -d "{\"name\":\"HA 試験 $DOM\",\"email\":\"ha@$DOM\",\"admin\":true}" "$HA_BASE/auth/dev-login" >/dev/null
  DRAFTS=$(ha_api GET /api/mailboxes | ha_json "[m['id'] for m in d if m['specialUse'] == 'drafts'][0]")
}
ha_create() {
  ha_api POST /api/drafts "{\"from\":\"ha@$DOM\",\"to\":[\"bob@$DOM\"],\"cc\":[],\"bcc\":[],\"subject\":\"$1\",\"text\":\"HA の試験\",\"html\":null,\"uploadIds\":[],\"inReplyTo\":null,\"forwardOf\":null,\"draftId\":null}" \
    | ha_json "d['draftId']"
}
ha_read() { ha_api GET "/api/drafts/$1"; }
ha_count() { ha_api GET "/api/messages/ids?mailboxId=$DRAFTS" | ha_json "len(d['ids'])"; }
ha_extra() {
  echo "== SMTP で受けたメールを IMAP・POP3 で読めるか（scripts/ha-test.py）"
  python3 scripts/ha-test.py
}
ha_check
