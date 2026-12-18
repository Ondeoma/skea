-- 通知のメールの中身（見出し・変更の前後・引用など. NotifyMail.Detail の JSON）. 送るときに、件名・文字の本文・HTML を作る.
-- 同じタスクの続けての変更を 1 通にまとめるとき、変更の前後を足し合わせる. 前の版が入れた行（null）は、subject・body をそのまま送る
alter table mail_outbox add column detail jsonb;
