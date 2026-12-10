-- 通知のメールの種類（送るときに、その種類のメールを止めていないかを確かめる）
alter table mail_outbox add column kind text;
