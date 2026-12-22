-- 別のプロジェクトへ移したタスクの、前のキー（SKEA-12 など）. 前のキーのリンク・コミットからも、今のタスクを開けるようにする.
-- 元のプロジェクトへ戻したときは、前のキーに戻して行を消す.
create table task_key_alias (
  key        text primary key,
  task_id    uuid not null references task(id) on delete cascade,
  project_id uuid not null references project(id) on delete cascade,  -- そのキーのプロジェクト（移す前）
  number     bigint not null,
  created_at timestamptz not null default now()
);
create index task_key_alias_task_idx on task_key_alias (task_id);
