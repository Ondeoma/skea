-- カスタムフィールドの値に含まれるキー（例: 移行元の Jira の課題キー）でも、コミット・プルリクエスト・ブランチをタスクにリンクするか
alter table custom_field add column scm_key boolean not null default false;
