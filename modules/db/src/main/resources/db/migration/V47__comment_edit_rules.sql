-- 自分のコメントを編集・削除できるか（プロジェクトごと）。
-- メンバー（ヘルプデスクではエージェント）の分と、ヘルプデスクの"ユーザ"が窓口で行う分を分ける。既定は、メンバーはできる（これまでどおり）・"ユーザ"はできない
alter table project add column comment_edit boolean not null default true;
alter table project add column comment_delete boolean not null default true;
alter table project add column help_requester_comment_edit boolean not null default false;
alter table project add column help_requester_comment_delete boolean not null default false;
