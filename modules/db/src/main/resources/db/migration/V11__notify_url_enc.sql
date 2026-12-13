-- 受信 Webhook（chat_hook）の URL（URL そのものが鍵）を暗号化して持つ（APP_SECRET の鍵. 文脈は notify_target.url_enc:<id>）.
-- 平文の url の値は、ここでは移さない（APP_SECRET は DB から分からないため）. 起動のときにコードで url_enc に移し、url を null にする.
-- 署名付きの Webhook（webhook）の URL は鍵ではないので、平文の url のまま
alter table notify_target add column url_enc text;
