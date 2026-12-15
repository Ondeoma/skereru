-- グレイリストで通った組み合わせを、最後に使った日時で消す（よくやりとりする相手が 60 日ごとに一時拒否されないように）。
-- 今ある行は、移し替えのときを最後に使った日時とする。
alter table greylist add column last_seen timestamptz not null default now();
