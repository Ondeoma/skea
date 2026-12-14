package skea.db

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import sbirds.auth.IdpUser
import skea.core.*
import skea.shared.*

import java.time.Instant
import java.util.UUID

/** ユーザー・グループ・セッション・ログイン途中の状態・APIキー。 */
final class UserStore(xa: Transactor[IO]) extends TxStore(xa) {

  private val userCols = fr"u.id, u.sub, u.name, u.email, u.avatar_url, u.is_admin, u.disabled, u.timezone"

  /** 使える利用者（管理者が無効にしていない. IdP（sruru）で止めていない）. */
  private val usable = UserSql.usable("u")

  // ---------------------------------------------------------------- ユーザー

  /**
   * ログイン時に作成・更新する。エージェント専用アカウントの sub ではログインさせない。
   * IdP で止めた印は外す（IdP がログインを許した＝使ってよいと判断したため. 管理者の disabled は変えない）。
   */
  def upsert(sub: String, name: String, email: Option[String], avatar: Option[String]): IO[User] =
    if AgentAccounts.isAgent(sub) then IO.raiseError(new IllegalArgumentException("エージェント専用アカウントではログインできません"))
    else
      tx(
        sql"""insert into app_user (id, sub, name, email, avatar_url, last_login_at) values (${UUID.randomUUID()}, $sub, $name, $email, $avatar, now())
          on conflict (sub) do update set name = excluded.name, email = excluded.email,
            avatar_url = case when app_user.avatar_key is not null then app_user.avatar_url else excluded.avatar_url end,
            last_login_at = now(), idp_revoked_at = null, idp_revoked_reason = null
          returning id, sub, name, email, avatar_url, is_admin, disabled, timezone""".query[User].unique
      )

  /**
   * まだログインしたことのない IdP の利用者を、メンション・担当者などの候補に出せるよう先に登録する（すでにあれば何もしない）。
   * ログインしたときに upsert が名前・アイコン・最後のログインを入れる。
   */
  def preRegister(u: IdpUser): IO[Unit] = tx(
    sql"""insert into app_user (id, sub, name, email) values (${UUID.randomUUID()}, ${u.sub}, ${u.name}, ${u.email})
          on conflict (sub) do nothing""".update.run
  ).void

  def find(id: UUID): IO[Option[User]] = tx(findC(id))

  def findC(id: UUID): ConnectionIO[Option[User]] =
    (fr"select" ++ userCols ++ fr"from app_user u where u.id = $id").query[User].option

  /** ログイン時に IdP の groups クレームで所属を置き換える。 */
  def syncGroups(userId: UUID, names: List[String]): IO[Unit] = tx {
    val ns = names.map(_.trim).filter(_.nonEmpty).distinct
    for {
      ids <- ns.traverse(n =>
        sql"""insert into user_group (id, name) values (${UUID.randomUUID()}, $n)
              on conflict (name) do update set name = excluded.name returning id""".query[UUID].unique
      )
      _ <- sql"delete from group_member where user_id = $userId".update.run
      _ <- ids.traverse_(g =>
        sql"insert into group_member (group_id, user_id) values ($g, $userId) on conflict do nothing".update.run
      )
    } yield ()
  }

  def groupsOf(userId: UUID): ConnectionIO[List[Group]] =
    sql"select g.id, g.name from user_group g join group_member m on m.group_id = g.id where m.user_id = $userId order by g.name"
      .query[Group].to[List]

  def withGroups(userId: UUID): IO[Option[(User, List[Group])]] = tx(usableWithGroups(userId))

  /** 使える利用者（無効・IdP で停止中でない）と所属。 */
  private def usableWithGroups(userId: UUID): ConnectionIO[Option[(User, List[Group])]] =
    (fr"select" ++ userCols ++ fr"from app_user u where u.id = $userId and" ++ usable).query[User].option
      .flatMap(_.traverse(u => groupsOf(u.id).map(u -> _)))

  // ---------------------------------------------------------------- IdP（sruru）で止める・戻す

  /** IdP で止める・戻す SQL（sbirds-lib の IdpRevokeSql）. */
  private val idp = IdpRevokeSql()

  /** IdP で止める: 印を付け（付いていれば時刻はそのまま）、画面のセッションを消す。API キーは消さず、使うたびに印を見て断る。 */
  def idpRevoke(sub: String, reason: String): IO[Unit] = tx(idp.revoke(sub, reason)).void

  /** IdP で戻す: IdP で止めた印だけを外す（管理者が付けた disabled は変えない）。 */
  def idpRestore(sub: String): IO[Unit] = tx(idp.restore(sub)).void

  /** IdP と照らし合わせる利用者の sub（開発用のログイン・エージェント専用アカウント・取り込みで作るログインできない人〈import:〉は除く. 止めた人も含める）。 */
  def oidcSubs: IO[List[String]] = tx(idp.subs(List(IdpRevokeSql.DevPrefix, AgentAccounts.Prefix, "import:")))

  def groupByName(name: String): IO[UUID] = tx(
    sql"""insert into user_group (id, name) values (${UUID.randomUUID()}, $name)
          on conflict (name) do update set name = excluded.name returning id""".query[UUID].unique
  )

  /** 一覧（管理画面・メンションの候補）。q で名前を絞る（byEmail なら、メールアドレスが同じ人も出す）。 */
  def list(q: Option[String], includeDisabled: Boolean, limit: Int = 500, byEmail: Boolean = true): IO[List[UserDto]] =
    tx {
      val where = List(
        q.filter(_.trim.nonEmpty).map(s =>
          fr"(u.name &@~ ${SearchQuery.phrase(s.trim)} or u.name ilike ${"%" + s.trim + "%"}" ++
            (if byEmail then fr"or lower(u.email) = ${s.trim.toLowerCase})" else fr")")
        ),
        Option.when(!includeDisabled)(usable)
      ).flatten
      (fr"""select u.id, u.name, u.email, u.avatar_url, u.is_admin, u.disabled, u.idp_revoked_at is not null, u.last_login_at,
                 coalesce((select array_agg(g.name order by g.name) from user_group g join group_member m on m.group_id = g.id where m.user_id = u.id), '{}')
          from app_user u""" ++ Sql.whereAnd(where) ++ fr"order by u.name limit $limit")
        .query[(UUID, String, Option[String], Option[String], Boolean, Boolean, Boolean, Option[Instant], List[String])]
        .map((id, n, e, a, ad, d, r, l, g) => UserDto(id, n, e, a, ad, d, l, g, r)).to[List]
    }

  def update(id: UUID, isAdmin: Option[Boolean], disabled: Option[Boolean]): IO[Boolean] = tx {
    val sets = List(isAdmin.map(v => fr"is_admin = $v"), disabled.map(v => fr"disabled = $v")).flatten
    if sets.isEmpty then findC(id).map(_.isDefined)
    else
      for {
        n <- (fr"update app_user" ++ Sql.set(sets) ++ fr"where id = $id").update.run
        _ <- if disabled.contains(true) then sql"delete from session where user_id = $id".update.run
        else 0.pure[ConnectionIO]
      } yield n > 0
  }

  /** 画面から登録したアイコン（S3 のキー）. */
  def avatarKey(id: UUID): IO[Option[String]] =
    tx(sql"select avatar_key from app_user where id = $id".query[Option[String]].option.map(_.flatten))

  /** アイコンを登録する（key が None なら外す）. 前のキーを返す. */
  def setAvatar(id: UUID, key: Option[String], url: Option[String]): IO[Option[String]] = tx(
    for {
      old <- sql"select avatar_key from app_user where id = $id".query[Option[String]].option.map(_.flatten)
      _ <- sql"update app_user set avatar_key = $key, avatar_url = $url where id = $id".update.run
    } yield old
  )

  def updateMe(id: UUID, name: Option[String], timezone: Option[String]): IO[Unit] = tx {
    val sets =
      List(name.map(_.trim).filter(_.nonEmpty).map(v => fr"name = $v"), timezone.map(v => fr"timezone = $v")).flatten
    if sets.isEmpty then ().pure[ConnectionIO]
    else (fr"update app_user" ++ Sql.set(sets) ++ fr"where id = $id").update.run.void
  }

  /** 名前・メール・ID でユーザーを探す（自動化・API の指定用）。 */
  /** ids の有効なユーザーの (ID, 名前, メールアドレス)。 */
  def namesAndEmails(ids: List[UUID]): IO[List[(UUID, String, Option[String])]] =
    if ids.isEmpty then IO.pure(Nil)
    else
      tx(sql"select id, name, email from app_user where id = any(${ids.toArray}) and not disabled".query[(
        UUID,
        String,
        Option[String]
      )].to[List])

  /** メールアドレスが同じ有効なユーザー。 */
  /**
   * 取り込みで作る、ログインできない利用者（ImportedPeople）。同じ名前で取り込みが作ったものがあれば、それを使う
   * （取り込み直しても増やさない）。
   */
  def importedPerson(name: String): IO[UUID] = tx(
    sql"""select id from app_user where sub like ${ImportedPeople.Prefix +
        "%"} and name = $name order by created_at limit 1"""
      .query[UUID].option.flatMap {
        case Some(id) => id.pure[ConnectionIO]
        case None =>
          sql"""insert into app_user (id, sub, name, disabled) values (${UUID.randomUUID()}, ${ImportedPeople.newSub()}, $name, true)
                returning id""".query[UUID].unique
      }
  )

  def idByEmail(addr: String): IO[Option[UUID]] =
    tx(
      sql"select id from app_user where not disabled and idp_revoked_at is null and lower(email) = lower(${addr.trim}) limit 1".query[
        UUID
      ].option
    )

  def resolve(s: String): IO[Option[UUID]] = tx {
    val t = s.trim
    uuidOpt(t) match {
      case Some(id) => sql"select id from app_user where id = $id".query[UUID].option
      case None =>
        sql"select id from app_user where not disabled and idp_revoked_at is null and (lower(email) = lower($t) or name = $t or sub = $t) order by last_login_at desc nulls last limit 1".query[
          UUID
        ].option
    }
  }

  // ---------------------------------------------------------------- エージェント専用アカウント

  private val agentWhere = fr"sub like ${AgentAccounts.Prefix + "%"}"

  /** 作る（メールなし・ログインしない）。 */
  def createAgent(name: String): IO[UUID] = tx(
    sql"insert into app_user (id, sub, name) values (${UUID.randomUUID()}, ${AgentAccounts.newSub()}, $name) returning id".query[
      UUID
    ].unique
  )

  def isAgent(id: UUID): IO[Boolean] =
    tx((fr"select exists(select 1 from app_user where id = $id and" ++ agentWhere ++ fr")").query[Boolean].unique)

  /** 一覧（キーは失効したものも含める）。 */
  def agents: IO[List[AgentAccountDto]] = tx(
    for {
      us <- (fr"select id, name, disabled, created_at from app_user where" ++ agentWhere ++ fr"order by name")
        .query[(UUID, String, Boolean, Instant)].to[List]
      ks <-
      (fr"""select k.user_id, k.id, k.name, k.prefix, k.scopes, k.created_at, k.last_used_at, k.expires_at, k.revoked_at is not null
                  from api_key k join app_user u on u.id = k.user_id where""" ++ agentWhere ++
        fr"order by k.created_at desc")
        .query[(UUID, UUID, String, String, List[String], Instant, Option[Instant], Option[Instant], Boolean)].to[List]
    } yield {
      val byUser = ks.groupMap(_._1)(k => AgentKeyDto(k._2, k._3, k._4, k._5, k._6, k._7, k._8, k._9))
      us.map((id, n, d, c) => AgentAccountDto(id, n, d, c, byUser.getOrElse(id, Nil)))
    }
  )

  /** 名前の変更・無効化（エージェント専用アカウントだけ）。 */
  def updateAgent(id: UUID, name: Option[String], disabled: Option[Boolean]): IO[Boolean] = tx {
    val sets = List(name.map(v => fr"name = $v"), disabled.map(v => fr"disabled = $v")).flatten
    val where = fr"where id = $id and" ++ agentWhere
    if sets.isEmpty then (fr"select count(*) from app_user" ++ where).query[Int].unique.map(_ > 0)
    else (fr"update app_user" ++ Sql.set(sets) ++ where).update.run.map(_ > 0)
  }

  // ---------------------------------------------------------------- 通知の設定

  def notifyPrefs(userId: UUID): IO[List[NotifyPrefDto]] =
    tx(sql"select kind, email, chat from notify_pref where user_id = $userId".query[(
      String,
      Boolean,
      Boolean
    )].to[List]).map { rows =>
      val m = rows.map(r => r._1 -> r).toMap
      NotificationKind.all.map(k => NotifyPrefDto(k, m.get(k).forall(_._2), m.get(k).forall(_._3)))
    }

  /** その種類の通知をチャット（stui）にも送るか（止めていなければ送る）。 */
  def chatWanted(userId: UUID, kind: String): IO[Boolean] =
    tx(sql"select not exists(select 1 from notify_pref where user_id = $userId and kind = $kind and not chat)".query[
      Boolean
    ].unique)

  def setNotifyPrefs(userId: UUID, prefs: List[NotifyPrefDto]): IO[Unit] = tx(
    prefs.filter(p => NotificationKind.all.contains(p.kind)).traverse_(p =>
      sql"""insert into notify_pref (user_id, kind, email, chat) values ($userId, ${p.kind}, ${p.email}, ${p.chat})
            on conflict (user_id, kind) do update set email = excluded.email, chat = excluded.chat""".update.run
    )
  )

  // ---------------------------------------------------------------- セッション

  /** claims: ログインしたときの LoginResult.sessionClaims（アプリの一覧・アカウントの確かめに要る項目だけ. 開発用のログインでは None）. */
  def createSession(hash: Array[Byte], userId: UUID, expires: Instant, claims: Option[String] = None): IO[Unit] = tx(
    sql"insert into session (token_hash, user_id, expires_at, sso_claims) values ($hash, $userId, $expires, $claims)".update.run.void
  )

  def findSession(hash: Array[Byte], now: Instant): IO[Option[(User, List[Group])]] = tx(
    sql"select user_id from session where token_hash = $hash and expires_at > $now".query[UUID].option.flatMap {
      case None => none[(User, List[Group])].pure[ConnectionIO]
      case Some(uid) => usableWithGroups(uid)
    }
  )

  /** セッションに持った項目（OIDC でログインしたとき. AppNames.fromStored で読む）. */
  def sessionClaims(hash: Array[Byte]): IO[Option[String]] =
    tx(sql"select coalesce(sso_claims, id_token) from session where token_hash = $hash".query[Option[
      String
    ]].option.map(_.flatten))

  /** セッションを消す. */
  def deleteSession(hash: Array[Byte]): IO[Unit] =
    tx(sql"delete from session where token_hash = $hash".update.run.void)

  def purgeExpired(now: Instant): IO[Unit] = tx(sql"delete from session where expires_at < $now".update.run *>
    sql"delete from login_state where created_at < now() - interval '1 hour'".update.run.void)

  // ---------------------------------------------------------------- ログイン途中の状態（OIDC）

  def saveLoginState(state: String, verifier: String, nonce: String, returnTo: String): IO[Unit] = tx(
    sql"insert into login_state (state, verifier, nonce, return_to) values ($state, $verifier, $nonce, $returnTo)".update.run.void
  )

  /** 取り出して消す（1回だけ使える）。 */
  def takeLoginState(state: String): IO[Option[(String, String, String)]] = tx(
    sql"""delete from login_state where state = $state and created_at > now() - interval '15 minutes'
          returning verifier, nonce, return_to""".query[(String, String, String)].option
  )

  // ---------------------------------------------------------------- APIキー

  private def keyDto(r: (
    UUID,
    String,
    String,
    List[String],
    Option[List[UUID]],
    Instant,
    Option[Instant],
    Option[Instant]
  )): ApiKeyDto =
    ApiKeyDto(r._1, r._2, r._3, r._4, r._5, r._6, r._7, r._8)

  def createKey(userId: UUID,
                name: String,
                prefix: String,
                hash: Array[Byte],
                scopes: List[String],
                projects: Option[List[UUID]],
                expires: Option[Instant]): IO[ApiKeyDto] = tx(
    sql"""insert into api_key (id, user_id, name, prefix, key_hash, scopes, project_ids, expires_at)
          values (${UUID.randomUUID()}, $userId, $name, $prefix, $hash, ${scopes.toArray}, ${projects.map(
        _.toArray
      )}, $expires)
          returning id, name, prefix, scopes, project_ids, created_at, expires_at, last_used_at"""
      .query[(
        UUID,
        String,
        String,
        List[String],
        Option[List[UUID]],
        Instant,
        Option[Instant],
        Option[Instant]
      )].unique.map(keyDto)
  )

  def keys(userId: UUID): IO[List[ApiKeyDto]] = tx(
    sql"""select id, name, prefix, scopes, project_ids, created_at, expires_at, last_used_at from api_key
          where user_id = $userId and revoked_at is null order by created_at desc"""
      .query[(UUID, String, String, List[String], Option[List[UUID]], Instant, Option[Instant], Option[Instant])].map(
        keyDto
      ).to[List]
  )

  def revokeKey(userId: UUID, id: UUID): IO[Boolean] = tx(
    sql"update api_key set revoked_at = now() where id = $id and user_id = $userId and revoked_at is null".update.run.map(
      _ > 0
    )
  )

  /** 有効なキー。最終使用日時は1分単位で記録する。 */
  def findKey(hash: Array[Byte],
              now: Instant): IO[Option[(User, List[Group], UUID, List[String], Option[List[UUID]])]] = tx(
    (fr"""select k.id, k.user_id, k.scopes, k.project_ids from api_key k join app_user u on u.id = k.user_id
          where k.key_hash = $hash and k.revoked_at is null and (k.expires_at is null or k.expires_at > $now) and""" ++
      usable).query[(UUID, UUID, List[String], Option[List[UUID]])].option.flatMap {
      case None => none.pure[ConnectionIO]
      case Some((kid, uid, scopes, projects)) =>
        for {
          _ <-
            sql"update api_key set last_used_at = $now where id = $kid and (last_used_at is null or last_used_at < $now - interval '1 minute')".update.run
          u <- findC(uid)
          gs <- groupsOf(uid)
        } yield u.map(x => (x, gs, kid, scopes, projects))
    }
  )
}
