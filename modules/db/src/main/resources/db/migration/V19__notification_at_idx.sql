-- 画面への知らせ（SSE）が、各ノードで毎秒「ある時刻より後の通知」を引くための索引
create index notification_at_idx on notification (at);
