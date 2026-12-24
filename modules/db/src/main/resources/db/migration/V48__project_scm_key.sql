-- 全プロジェクト共通の接続で、「コミットのリンクにも使う」カスタムフィールドの値から探してよい、移行元のキー（NEW-123 の NEW）.
-- システム管理者がプロジェクトごとに登録する. 登録の無いキーは、共通の接続ではフィールドの値から探さない（プロジェクトだけの連携では、今までどおり探す）.
create table project_scm_key (
  project_id uuid not null references project(id) on delete cascade,
  prefix     text not null check (prefix ~ '^[A-Z][A-Z0-9]{1,9}$'),
  primary key (prefix, project_id)
);
create index project_scm_key_project_idx on project_scm_key (project_id);

-- 今のフィールドの値にあるキーは、登録済みにする（今までのリンクを止めない）
insert into project_scm_key (project_id, prefix)
select distinct t.project_id, k.m[2] from custom_field f
  join task_field_value v on v.field_id = f.id
  join task t on t.id = v.task_id and t.project_id = f.project_id and t.deleted_at is null
  cross join lateral regexp_matches(upper(v.value #>> '{}'),
    '(^|[^A-Z0-9_-])([A-Z][A-Z0-9]{1,9})-[1-9][0-9]*(?![A-Z0-9_])', 'g') as k(m)
where f.scm_key and f.kind in ('text', 'textarea');
