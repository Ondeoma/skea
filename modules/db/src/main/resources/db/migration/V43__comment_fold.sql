-- コメントがこの数を超えたら、タスクを開いたときに古いコメントを畳む（最新のこの数だけ出す. 0 なら畳まない）
alter table project add column comment_fold integer not null default 5 check (comment_fold >= 0);
