-- ヘルプデスクの「問い合わせ」として作られたタスクの印（窓口・代理の起票・MCP の create_help_request で作ったもの）.
-- エージェントが自分で作ったタスクと、ボード・バックログ・一覧で見分けるのに使う.
alter table task add column inquiry boolean not null default false;

-- 既存のタスク: ヘルプデスクのプロジェクトで、報告者がエージェント（閲覧以上のメンバー・システム管理者）でないものを問い合わせとみなす.
-- 窓口の"ユーザ"のほか、取り込んだログインできない報告者（Jira の顧客など）もこちらに入る.
update task t set inquiry = true
  from project p
  where p.id = t.project_id and p.helpdesk and t.reporter_id is not null
    and not exists(select 1 from app_user u where u.id = t.reporter_id and u.is_admin)
    and not exists(select 1 from project_member m
                   where m.project_id = t.project_id and m.user_id = t.reporter_id and m.role <> 'requester')
    and not exists(select 1 from project_group_member pg join group_member gm on gm.group_id = pg.group_id
                   where pg.project_id = t.project_id and gm.user_id = t.reporter_id and pg.role <> 'requester');
