-- プロジェクトをまたぐボード（/board）での並び順（fractional index. 全員で共有する優先順位. 未設定のものは下に並ぶ）
alter table task add column global_rank text;
