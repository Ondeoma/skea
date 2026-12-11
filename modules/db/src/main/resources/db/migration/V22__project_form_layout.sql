-- 作成フォームと窓口の新しい問い合わせの項目の並び（{"task": [...], "help": [...]}. 空なら既定の並び）
alter table project add column form_layout jsonb not null default '{}';
