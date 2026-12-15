-- IMAP の定期的な同期: ほかのメールサービスの直近のメールを、決めた間隔で取り込む（取り込むだけの一方向）.
-- 接続情報は SecretBox で暗号化して持ち続ける（文脈 imap_sync.secret:<id>）. 消すまで残る.
create table imap_sync (
  id               uuid primary key,
  user_id          uuid not null references app_user(id) on delete cascade,
  source           text not null,                 -- 表示用（user@imap.gmail.com）
  secret           text not null,                 -- IMAP の接続情報（SecretBox で暗号化）
  interval_minutes int not null check (interval_minutes between 5 and 1440),
  enabled          boolean not null default true,
  next_run_at      timestamptz not null default now(),
  node             text,                          -- 同期しているノード
  lease_until      timestamptz,                   -- この時刻を過ぎたら、ほかのノードが引き継げる
  last_run_at      timestamptz,
  last_imported    int not null default 0,
  last_error       text,
  failures         int not null default 0,        -- 続けて失敗した回数（上限で止める）
  created_at       timestamptz not null default now()
);
create index imap_sync_user on imap_sync (user_id, created_at);
create index imap_sync_due on imap_sync (next_run_at) where enabled;

-- 同期で取り込み元のメールを見たか（フォルダ・UIDVALIDITY・UID ごと）. 見たものは、skereru で移したり消したりしても取り込み直さない.
-- 同期の範囲（直近1日）より十分古いものは消す.
create table imap_sync_seen (
  sync_id     uuid not null references imap_sync(id) on delete cascade,
  folder      text not null,
  uidvalidity bigint not null,
  uid         bigint not null,
  seen_at     timestamptz not null default now(),
  primary key (sync_id, folder, uidvalidity, uid)
);
create index imap_sync_seen_at on imap_sync_seen (seen_at);
