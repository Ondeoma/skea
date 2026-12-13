package skea.auth

/** skea の APIキー（skea_ で始まる）. */
object ApiKeys extends sbirds.auth.ApiKeys("skea_")

/** skea の秘密の値の暗号化（鍵の salt は skea 固有. 変えると保存済みの値を復号できなくなる）. */
object SecretBox {

  /** previous は前の APP_SECRET（APP_SECRET_PREVIOUS. 入れ替えのときだけ. 読むときだけ使う）. */
  def apply(secret: String, previous: List[String] = Nil): sbirds.auth.SecretBox =
    new sbirds.auth.SecretBox(secret, "skea-secret-box:", previous)
}

type SecretBox = sbirds.auth.SecretBox
