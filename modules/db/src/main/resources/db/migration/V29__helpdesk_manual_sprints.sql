-- ヘルプデスクのプロジェクトでも、ふつうのスプリント管理（バックログ・計画中のスプリント・スプリントの完了）を使えるようにする.
-- helpdesk_manual_sprints が false（既定）なら、これまでどおり全タスクを 1 つのアクティブスプリントに置く（V6 のトリガー）.
-- true なら、タスクのスプリントは自由に変えられる（新しい問い合わせは、窓口の作成処理がアクティブスプリントに入れる）.
alter table project add column helpdesk_manual_sprints boolean not null default false;

create or replace function task_helpdesk_sprint() returns trigger language plpgsql as $$
begin
  if exists(select 1 from project where id = new.project_id and helpdesk and not helpdesk_manual_sprints) then
    new.sprint_id := helpdesk_sprint(new.project_id);
  end if;
  return new;
end $$;

create or replace function sprint_helpdesk_guard() returns trigger language plpgsql as $$
begin
  if old.state = 'active' and new.state <> 'active'
     and exists(select 1 from project where id = old.project_id and helpdesk and not helpdesk_manual_sprints) then
    raise exception 'ヘルプデスクのプロジェクトでは、アクティブスプリントは自動で管理します';
  end if;
  return new;
end $$;
