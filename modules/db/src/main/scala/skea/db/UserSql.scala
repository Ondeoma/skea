package skea.db

import doobie.*
import doobie.implicits.*
import sbirds.db.Sql

/** 利用者の列の共通の SQL。 */
object UserSql {

  /** 画面に出す名前（無効な利用者は「（無効）」を付ける. 無効にしても、退職などで消えても、最後の名前で残る）。alias は app_user の別名. */
  def shownName(alias: String): Fragment =
    Fragment.const(s"(case when $alias.disabled then $alias.name || '（無効）' else $alias.name end)")

  /** 使える利用者（管理者が無効にしていない. IdP（sruru）で止めていない）. 選ぶ候補・宛先の絞り込みに使う. alias は app_user の別名. */
  def usable(alias: String): Fragment = Fragment.const(s"(not $alias.disabled and $alias.idp_revoked_at is null)")

  /**
   * q があれば「and（名前かメールアドレスが q を含む）」（メンションの候補の絞り込み）. alias は app_user の別名.
   * 全角・半角、英字の大小、カタカナ・ひらがなの違いは問わない.
   */
  def matching(alias: String, q: Option[String]): Fragment =
    q.map(_.trim).filter(_.nonEmpty).fold(Fragment.empty) { s =>
      fr"and (" ++ Sql.foldedLike(Fragment.const(s"$alias.name"), s) ++ fr"or" ++
        Sql.foldedLike(Fragment.const(s"coalesce($alias.email, '')"), s) ++ fr")"
    }
}
