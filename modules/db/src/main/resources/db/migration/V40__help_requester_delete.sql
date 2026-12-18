-- ヘルプデスク: 問い合わせした"ユーザ"（起票した本人）が、窓口で問い合わせを削除できるか（既定はできない）
alter table project add column help_requester_delete boolean not null default false;
