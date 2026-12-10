-- 内部の添付（ヘルプデスクの内部メモに貼ったもの）。窓口の"ユーザ"には一覧にもダウンロードにも出さない
alter table attachment add column internal boolean not null default false;
