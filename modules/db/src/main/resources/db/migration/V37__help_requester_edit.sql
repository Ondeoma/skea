-- ヘルプデスク: 問い合わせした"ユーザ"（起票した本人）が、窓口で問い合わせの本文を編集できるか（既定はできない）
alter table project add column help_requester_edit boolean not null default false;
