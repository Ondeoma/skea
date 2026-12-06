-- タスクにリンクしたプルリクエスト（Webhook の pull_request で、タイトル・説明・ブランチ名のタスクキーから結び付ける）と、その CI の結果
create table task_pull (
  task_id    uuid not null references task(id) on delete cascade,
  repo_id    uuid not null references scm_repo(id) on delete cascade,
  repo_name  text not null,
  number     int not null,
  title      text not null,
  url        text not null,
  state      text not null check (state in ('open', 'closed', 'merged')),
  branch     text,
  head_sha   text,
  ci_state   text,                                -- 先頭のコミットの CI の全体（どれかが失敗なら失敗）
  ci_url     text,
  ci_runs    jsonb not null default '{}'::jsonb,  -- ワークフローごとの結果 {名前: {state, url}}（後から届いた成功で失敗を消さない）
  updated_at timestamptz not null default now(),
  primary key (task_id, repo_id, repo_name, number)
);
create index task_pull_head_idx on task_pull (repo_id, head_sha);
