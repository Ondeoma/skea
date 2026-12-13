-- 平文で持っていた秘密の値を、APP_SECRET の鍵で暗号化して持つ（lib の SecretBox の v2. 文脈は 表.列:id）。
-- 平文の列の値は、ここでは移さない（APP_SECRET は DB から分からないため）。起動のときにコードで *_enc に暗号化して入れ、平文の列を空にする。
-- 平文の列は、移し終えたことを確かめてから次の版で消す。

-- Webhook の送り先の URL（stui の受信 Webhook の URL は、URL そのものが鍵）と、署名の秘密
alter table webhook
  add column url_enc    text,
  add column secret_enc text,
  alter column url drop not null,
  alter column secret drop not null;

-- リポジトリの Webhook の署名の秘密
alter table scm_repo
  add column secret_enc text,
  alter column secret drop not null;

-- 自動化の受信 Webhook のトークン: 引くためのハッシュ（sha256 の 16 進）と、画面に表示し直すための暗号文
alter table automation_rule
  add column incoming_token_hash text unique,
  add column incoming_token_enc  text;
