-- リポジトリ連携の Webhook を、skea の画面から API で登録した日時・最後の失敗のわけと、Webhook が最後に届いた日時
alter table scm_repo add column hook_registered_at timestamptz;
alter table scm_repo add column hook_error text;
alter table scm_repo add column last_hook_at timestamptz;
