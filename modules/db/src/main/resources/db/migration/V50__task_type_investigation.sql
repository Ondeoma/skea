-- タスクの種類に「調査依頼」（investigation）を足す
alter table task drop constraint task_type_check;
alter table task add constraint task_type_check
  check (type in ('task', 'bug', 'story', 'epic', 'improvement', 'investigation'));
