-- 定期の取り込みの最後の失敗が、待っても直らない認証・権限の失敗（トークンの期限切れなど）か. 管理者の画面の帯で、すぐに知らせる
alter table scm_repo add column last_error_auth boolean not null default false;
