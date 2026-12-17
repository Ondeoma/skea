-- ヘルプデスクの窓口で、問い合わせする"ユーザ"がエージェントをメンションできるか（プロジェクトごと. 既定はできない）
alter table project add column help_mention_agents boolean not null default false;
