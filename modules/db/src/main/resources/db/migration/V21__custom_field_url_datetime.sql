-- カスタムフィールドの種類に URL（url）と日時（datetime. タイムゾーン付きの ISO 8601 の文字列）を足す
alter table custom_field drop constraint custom_field_kind_check;
alter table custom_field add constraint custom_field_kind_check
  check (kind in ('text', 'textarea', 'url', 'datetime', 'checkbox', 'radio', 'select'));
