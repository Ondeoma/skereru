-- ベイズで学習したメール（利用者・本文の blob ごと）。同じメールを二度数えず、判定を付け替えたときは前の学習を取り消すため.
-- 移動はコピーと削除なので message の id は変わる. 本文の blob で覚える.
create table bayes_learned (
  user_id uuid not null,
  blob_id text not null,
  spam    boolean not null,
  at      timestamptz not null default now(),
  primary key (user_id, blob_id)
);
