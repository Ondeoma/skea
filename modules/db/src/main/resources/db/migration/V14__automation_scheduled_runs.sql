-- 定期トリガーのルールが動いた回数（「N 回実行したら終了」. トリガーを変えたら 0 に戻す）
alter table automation_rule add column scheduled_runs integer not null default 0;
