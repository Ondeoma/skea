-- 窓口の問い合わせの画面に、ウォッチしているエージェントの一覧を出すか（既定は出さない）
alter table project add column help_show_watchers boolean not null default false;
