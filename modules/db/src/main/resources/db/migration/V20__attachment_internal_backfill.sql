-- これまでに内部メモ（内部コメント）にだけ貼られた添付を内部にする（説明・公開のコメントから参照しているものは公開のまま）
update attachment a set internal = true
where exists(select 1 from comment c
             where c.task_id = a.task_id and c.internal and c.deleted_at is null
               and c.body::text like '%/api/attachments/' || a.id::text || '%')
  and not exists(select 1 from comment c
                 where c.task_id = a.task_id and not c.internal and c.deleted_at is null
                   and c.body::text like '%/api/attachments/' || a.id::text || '%')
  and not exists(select 1 from task t
                 where t.id = a.task_id and t.description::text like '%/api/attachments/' || a.id::text || '%');
