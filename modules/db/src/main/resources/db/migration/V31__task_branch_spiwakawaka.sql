-- タスクにリンクしたブランチ（push・ブランチの作成の Webhook で、ブランチ名のタスクキーから結び付ける. 消されたら deleted_at）
create table task_branch (
  task_id    uuid not null references task(id) on delete cascade,
  repo_id    uuid not null references scm_repo(id) on delete cascade,
  repo_name  text not null,
  name       text not null,
  url        text not null,
  deleted_at timestamptz,
  created_at timestamptz not null default now(),
  updated_at timestamptz not null default now(),
  primary key (task_id, repo_id, repo_name, name)
);
create index task_branch_repo_idx on task_branch (repo_id, repo_name, name);

-- 連携のサービスの Forgejo を spiwakawaka に替える（spiwakawaka は Forgejo と同じ形の Webhook を送るので、登録はそのまま使える）
alter table scm_repo drop constraint if exists scm_repo_provider_check;
update scm_repo set provider = 'spiwakawaka' where provider = 'forgejo';
alter table scm_repo add constraint scm_repo_provider_check check (provider in ('github', 'gitlab', 'bitbucket', 'spiwakawaka'));
