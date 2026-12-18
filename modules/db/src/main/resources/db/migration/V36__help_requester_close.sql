-- ヘルプデスク: 問い合わせした"ユーザ"（起票した本人）が、窓口で問い合わせを完了にし、完了したものを再開できるか（既定はできる）
alter table project add column help_requester_close boolean not null default true;
