package skea.db

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import skea.shared.*

import java.util.UUID

final case class EmojiRow(name: String, s3Key: String, contentType: String, createdBy: Option[UUID])

/** カスタム絵文字の追加の結果。 */
enum EmojiCreate {
  case Created, NameTaken, TooMany
}

/** リアクションに使えるカスタム絵文字（システム全体）。maxCount は登録できる数の上限（CUSTOM_EMOJI_MAX）。 */
final class EmojiStore(xa: Transactor[IO], maxCount: Int = EmojiStore.DefaultMax) extends TxStore(xa) {

  def list: IO[List[CustomEmojiDto]] = tx(
    sql"select e.name, u.name from custom_emoji e left join app_user u on u.id = e.created_by order by e.name".query[(
      String,
      Option[String]
    )].map((n, by) => CustomEmojiDto(n, CustomEmoji.url(n), by)).to[List]
  )

  def find(name: String): IO[Option[EmojiRow]] =
    tx(sql"select name, s3_key, content_type, created_by from custom_emoji where name = $name".query[EmojiRow].option)

  /**
   * 追加する。同じ名前があれば NameTaken、すでに上限の数があれば TooMany（今ある分は消さない）。
   * 数えるのと追加を勧告ロックで 1 つずつにし、同時に来ても上限を超えないようにする。
   */
  def create(name: String, key: String, contentType: String, by: UUID): IO[EmojiCreate] = tx(
    for {
      _ <- sql"select pg_advisory_xact_lock(hashtext('skea.custom_emoji'))".query[Unit].unique
      taken <- sql"select exists(select 1 from custom_emoji where name = $name)".query[Boolean].unique
      count <- sql"select count(*) from custom_emoji".query[Long].unique
      r <-
        if taken then EmojiCreate.NameTaken.pure[ConnectionIO]
        else if count >= maxCount then EmojiCreate.TooMany.pure[ConnectionIO]
        else
          sql"""insert into custom_emoji (id, name, s3_key, content_type, created_by) values (${UUID.randomUUID()}, $name, $key, $contentType, $by)
                on conflict (name) do nothing""".update.run.map(n =>
            if n > 0 then EmojiCreate.Created else EmojiCreate.NameTaken
          )
    } yield r
  )

  def delete(name: String): IO[Unit] = tx(sql"delete from custom_emoji where name = $name".update.run.void)
}

object EmojiStore {

  /** 登録できるカスタム絵文字の数の既定の上限。 */
  val DefaultMax = 1000
}
