package skea.db

import doobie.*

/** 利用者の列の共通の SQL。 */
object UserSql {

  /** 画面に出す名前（無効な利用者は「（無効）」を付ける. 無効にしても、退職などで消えても、最後の名前で残る）。alias は app_user の別名. */
  def shownName(alias: String): Fragment =
    Fragment.const(s"(case when $alias.disabled then $alias.name || '（無効）' else $alias.name end)")
}
