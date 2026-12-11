-- "ユーザ"のグループを、所属しない"ユーザ"にも共有先として公開する
alter table requester_group add column open_to_all boolean not null default false;
