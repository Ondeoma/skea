package skea.api

import cats.effect.*
import doobie.Transactor
import sbirds.db.JobLock
import sbirds.http.SecretRewrap
import skea.auth.SecretBox

/** DB に暗号化して持つ秘密の値（APP_SECRET の鍵. 文脈は `表.列:行の鍵`）を、今の鍵の v2 にそろえる. */
object Secrets {

  /** 前の版の平文の列（暗号文の列に移して null にする. 受信 Webhook のトークンは引くためのハッシュも入れる）. */
  val plains: List[SecretRewrap.Plain] = List(
    SecretRewrap.Plain("webhook", "url", "url_enc"),
    SecretRewrap.Plain("webhook", "secret", "secret_enc"),
    SecretRewrap.Plain("scm_repo", "secret", "secret_enc"),
    SecretRewrap.Plain("automation_rule", "incoming_token", "incoming_token_enc", hash = Some("incoming_token_hash"))
  )

  /** 暗号文の列（plains の暗号文の列のほか. integration_token の行の鍵は利用者と相手）. */
  val columns: List[SecretRewrap.Column] =
    List(SecretRewrap.IntegrationToken, SecretRewrap.Column("scm_repo", "token_enc"))

  /**
   * 起動のときに裏で 1 回動かす（JobLock で 1 台だけ）. 前の版の平文の列を暗号化してから、
   * 前の形式（v1）・前の鍵（APP_SECRET_PREVIOUS）の暗号文を書き直す. 何度動かしても同じ.
   */
  def migrate(xa: Transactor[IO], lock: JobLock, box: SecretBox): IO[Unit] =
    SecretRewrap.run(xa, lock, box)(columns, plains)
}
