-- 自動化のルールを最後に保存した人（実行ユーザーを指定していないルールは、この人の権限で動く）
alter table automation_rule add column updated_by uuid references app_user(id);
update automation_rule set updated_by = created_by;
