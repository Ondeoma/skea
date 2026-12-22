-- リポジトリ連携を、全プロジェクト共通の接続にもできるようにする. project_id が空の scm_repo が共通の接続（システム管理者が管理画面で登録する）.
-- 今ある連携を共通にするときは project_id を空にするだけなので、Webhook の URL・秘密の値・トークン・結び付いたものはそのまま残る.
alter table scm_repo alter column project_id drop not null;
-- 定期の取り込みの最後の失敗（うまくいったら消す）と、相手の回数の上限に当たったときに次に読む日時
alter table scm_repo add column last_error text;
alter table scm_repo add column last_error_at timestamptz;
alter table scm_repo add column next_poll_at timestamptz;

-- プロジェクトごとの、共通の接続の使い方（行が無ければ「使う」）
create table project_scm (
  project_id uuid primary key references project(id) on delete cascade,
  mode       text not null check (mode in ('on', 'off', 'selected')),
  repos      text[] not null default '{}'   -- selected のときのリポジトリ（owner/repo. 小文字）
);

-- 一括監視の定期の取り込みで、リポジトリごとにどこまで読んだか（更新のあったものだけを読むため）
create table scm_repo_cursor (
  repo_id    uuid not null references scm_repo(id) on delete cascade,
  repo_name  text not null,
  updated_at timestamptz not null,   -- 相手のサービスでの、リポジトリの更新の日時
  commits_at timestamptz,            -- コミットを最後に読めた日時
  pulls_at   timestamptz,            -- プルリクエストを最後に読めた日時
  primary key (repo_id, repo_name)
);
