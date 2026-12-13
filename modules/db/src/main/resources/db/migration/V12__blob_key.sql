-- 保存したメッセージの鍵（エンベロープ暗号化）.
-- 本文はデータの鍵で暗号化し、データの鍵は APP_SECRET の鍵（SecretBox v2. 文脈は blob_key.wrapped:<id>）で包んでここに持つ.
-- APP_SECRET を入れ替えたら、起動のときに包み直すだけで、本文は書き直さない.
-- purpose:
--   enc: 本文を暗号化する鍵（id が最大のものを使う）
--   id: 本文から ID（HMAC）を作る鍵（1 つだけ. APP_SECRET を変えても ID は変わらない）
--   legacy-enc・legacy-id: 前の版で APP_SECRET から作っていた鍵（前の版で保存した本文を読むときだけ使う）
create table blob_key (
  id         int primary key,
  purpose    text not null check (purpose in ('enc', 'id', 'legacy-enc', 'legacy-id')),
  wrapped    text not null,
  created_at timestamptz not null default now()
);

create unique index blob_key_one_id on blob_key (purpose) where purpose = 'id';

-- 本体ごとの、暗号化と ID に使った鍵（blob_key の id）. null は前の版の鍵（legacy-enc・legacy-id）か、暗号化していないもの
alter table blob add column enc_key int, add column id_key int;

-- 全メールの暗号化し直し（管理者が頼んだときだけ. 1 行だけ. skereru.storage.BlobRotation）
create table blob_rotation (
  id           int primary key default 1 check (id = 1),
  rekey_ids    boolean not null,
  requested_at timestamptz not null default now(),
  finished_at  timestamptz,
  cursor_id    text,
  done         bigint not null default 0,
  failed       bigint not null default 0
);
