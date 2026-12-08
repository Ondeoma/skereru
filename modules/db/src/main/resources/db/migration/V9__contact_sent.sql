-- 自分から送ったことのある相手（受信で覚えた相手と分ける）。よく似たドメインの判定で守るドメイン（取引先）と、
-- 初めての差出人の注意の表示に使う
alter table contact add column sent int not null default 0;

-- これまでの分は、送信済みのメールの宛先から埋める
update contact c set sent = 1
 where exists (select 1 from message m join mailbox b on b.id = m.mailbox_id
                where m.user_id = c.user_id and b.special_use = 'sent'
                  and position(c.address in lower(m.to_addrs || ' ' || m.cc_addrs)) > 0);
