-- リポジトリ連携の「過去の分の取り込み」の進み具合と結果（状態・開始・終了・件数・誤り. 複数台でも見えるよう DB に持つ）
alter table scm_repo add column backfill jsonb;
