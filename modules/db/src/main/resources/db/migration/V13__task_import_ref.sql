-- 取り込み元の課題キー（Jira の ABC-12 など）。説明の中の課題リンクを、取り込んだタスクへのリンクに差し替えるのに使う。
-- 後から取り込んだ課題へのリンクも、前に取り込んだタスクの説明の中で差し替えられるように残しておく。
alter table task add column import_ref text;
create index task_import_ref_idx on task (project_id, import_ref) where import_ref is not null and deleted_at is null;
