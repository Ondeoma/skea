-- 最近使った絵文字（利用者ごと. 絵文字の選択画面の「最近」. 端末をまたいで同じものを出す. 読み書きは sbirds.db.RecentEmojiStore）
create table user_recent_emoji (
  user_id    uuid primary key references app_user(id) on delete cascade,
  emojis     text[] not null default '{}',
  updated_at timestamptz not null default now()
);
