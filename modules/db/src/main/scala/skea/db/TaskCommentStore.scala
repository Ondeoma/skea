package skea.db

import sbirds.db.*

import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import doobie.postgres.circe.jsonb.implicits.*
import io.circe.Json
import skea.core.*
import skea.shared.*

import java.time.Instant
import java.util.UUID

/** タスクのコメント（リアクション・下書き）と添付。 */
trait TaskCommentStore extends TxStore {
  this: TaskStore =>

  // ---------------------------------------------------------------- コメント

  private val commentSelect =
    fr"""select c.id, c.task_id, u.id,""" ++ UserSql.shownName("u") ++
      fr""", u.avatar_url, c.body, c.via, c.created_at, c.updated_at, c.internal
         from comment c left join app_user u on u.id = c.author_id"""

  private type CommentRow = (UUID, UUID, Option[UserBrief], Json, String, Instant, Instant, Boolean)

  /** コメントごとのリアクション（絵文字の並びは最初に付けられた順）。 */
  private def reactionsC(ids: List[UUID]): ConnectionIO[Map[UUID, List[ReactionDto]]] =
    if ids.isEmpty then Map.empty[UUID, List[ReactionDto]].pure[ConnectionIO]
    else
      sql"""select r.comment_id, r.emoji, u.id, u.name, u.avatar_url from comment_reaction r join app_user u on u.id = r.user_id
            where r.comment_id = any(${ids.toArray}) order by r.created_at""".query[
        (UUID, String, UserBrief)
      ].to[List].map(_.groupBy(_._1).map {
        (cid, rs) => cid -> rs.map(_._2).distinct.map(e => ReactionDto(e, rs.filter(_._2 == e).map(_._3)))
      })

  private def commentDtos(rows: List[CommentRow]): ConnectionIO[List[CommentDto]] =
    reactionsC(rows.map(_._1)).map(rs =>
      rows.map(r =>
        CommentDto(r._1, r._2, r._3, r._4, RichText.toHtml(r._4), r._5, r._6, r._7, rs.getOrElse(r._1, Nil), r._8)
      )
    )

  /** タスクのコメント。withInternal が false なら内部コメント（エージェントだけに見えるもの）を除く（ヘルプデスクの"ユーザ"）。 */
  def comments(taskId: UUID, withInternal: Boolean = true): IO[List[CommentDto]] =
    tx((commentSelect ++ fr"where c.task_id = $taskId and c.deleted_at is null" ++
      (if withInternal then Fragment.empty else fr"and not c.internal") ++ fr"order by c.created_at").query[
      CommentRow
    ].to[List].flatMap(commentDtos))

  def comment(id: UUID): IO[Option[CommentDto]] = tx((commentSelect ++
    fr"where c.id = $id and c.deleted_at is null").query[CommentRow].to[List].flatMap(commentDtos).map(_.headOption))

  def addComment(taskId: UUID,
                 author: Option[UUID],
                 body: Json,
                 text: String,
                 via: String,
                 internal: Boolean = false,
                 at: Option[Instant] = None): IO[CommentDto] = tx {
    val id = UUID.randomUUID()
    // at（日時を指定した投稿. 移行など）なら、タスクの更新日時は変えない
    sql"""insert into comment (id, task_id, author_id, body, body_text, via, internal, created_at, updated_at)
          values ($id, $taskId, $author, $body, $text, $via, $internal, coalesce($at, now()), coalesce($at, now()))""".update.run *>
      sql"update task set updated_at = now() where id = $taskId".update.run.whenA(at.isEmpty) *>
      (commentSelect ++ fr"where c.id = $id").query[CommentRow].to[List].flatMap(commentDtos).map(_.head)
  }

  /** リアクションを付ける・外す。 */
  def react(commentId: UUID, userId: UUID, emoji: String, on: Boolean): IO[Unit] = tx(if on then
    sql"insert into comment_reaction (comment_id, user_id, emoji) values ($commentId, $userId, $emoji) on conflict do nothing".update.run.void
  else
    sql"delete from comment_reaction where comment_id = $commentId and user_id = $userId and emoji = $emoji".update.run.void)

  def updateComment(id: UUID, body: Json, text: String): IO[Unit] =
    tx(sql"update comment set body = $body, body_text = $text, updated_at = now() where id = $id".update.run.void)

  /**
   * コメントを内部にする・公開にする。本文に貼った添付もそろえる
   * （内部にするときは、タスクの説明やほかの公開のコメントからも参照しているものは公開のまま）。
   */
  def setCommentInternal(taskId: UUID, id: UUID, internal: Boolean, files: Set[UUID]): IO[Unit] = tx(
    sql"update comment set internal = $internal where id = $id and task_id = $taskId".update.run *>
      (if internal then
         sql"""update attachment a set internal = true
               where a.task_id = $taskId and a.id = any(${files.toArray}) and not a.internal
                 and not exists(select 1 from comment c
                                where c.task_id = a.task_id and not c.internal and c.deleted_at is null
                                  and c.body::text like '%/api/attachments/' || a.id::text || '%')
                 and not exists(select 1 from task t
                                where t.id = a.task_id
                                  and t.description::text like '%/api/attachments/' || a.id::text || '%')"""
       else
         sql"update attachment set internal = false where task_id = $taskId and id = any(${files.toArray}) and internal"
      ).update.run.void
  )

  def deleteComment(id: UUID): IO[Unit] = tx(sql"update comment set deleted_at = now() where id = $id".update.run.void)

  def commentAuthor(id: UUID): IO[Option[(UUID, Option[UUID])]] =
    tx(sql"select task_id, author_id from comment where id = $id and deleted_at is null".query[(
      UUID,
      Option[UUID]
    )].option)

  // ---------------------------------------------------------------- コメントの下書き

  def draft(userId: UUID, taskId: UUID): IO[Option[DraftDto]] = tx(
    sql"select body, updated_at from comment_draft where user_id = $userId and task_id = $taskId".query[DraftDto].option
  )

  def saveDraft(userId: UUID, taskId: UUID, body: Json): IO[Unit] = tx(
    sql"""insert into comment_draft (user_id, task_id, body) values ($userId, $taskId, $body)
          on conflict (user_id, task_id) do update set body = excluded.body, updated_at = now()""".update.run.void
  )

  def deleteDraft(userId: UUID, taskId: UUID): IO[Unit] =
    tx(sql"delete from comment_draft where user_id = $userId and task_id = $taskId".update.run.void)

  // ---------------------------------------------------------------- 添付

  def attachments(id: UUID): IO[List[AttachmentDto]] = tx(attachmentsC(id))

  def attachmentsC(id: UUID): ConnectionIO[List[AttachmentDto]] =
    (fr"""select a.id, a.file_name, a.size, a.content_type, u.id,""" ++ UserSql.shownName("u") ++
      fr""", u.avatar_url, a.created_at, a.internal
          from attachment a left join app_user u on u.id = a.created_by where a.task_id = $id order by a.created_at""")
      .query[(UUID, String, Long, String, Option[UserBrief], Instant, Boolean)]
      .map((aid, n, size, ct, by, at, internal) =>
        AttachmentDto(aid, n, size, ct, by, at, s"/api/attachments/$aid", internal)
      ).to[List]

  /** 添付を足す（at は取り込みのときの元の日時）。 */
  def addAttachment(taskId: UUID,
                    key: String,
                    name: String,
                    size: Long,
                    ct: String,
                    sha: String,
                    by: UUID,
                    at: Option[Instant] = None,
                    internal: Boolean = false): IO[UUID] =
    tx {
      val id = UUID.randomUUID()
      sql"""insert into attachment (id, task_id, s3_key, file_name, size, content_type, sha256, created_by, created_at, internal)
          values ($id, $taskId, $key, $name, $size, $ct, $sha, $by, coalesce($at, now()), $internal)""".update.run.as(
        id
      )
    }

  def attachment(id: UUID): IO[Option[AttachmentRow]] =
    tx(sql"select task_id, s3_key, file_name, content_type, size, internal from attachment where id = $id".query[
      AttachmentRow
    ].option)

  /**
   * 公開の本文から参照している添付（そのタスクのもの）を、公開にする。
   * 逆（内部メモから参照した公開の添付を内部にする）はしない。相手に見えていたファイルが、引用しただけで消えてしまうため。
   */
  def publishAttachments(taskId: UUID, ids: Set[UUID]): IO[Unit] =
    IO.whenA(ids.nonEmpty)(tx(
      sql"""update attachment set internal = false
            where task_id = $taskId and id = any(${ids.toArray}) and internal""".update.run.void
    ))

  def setAttachmentInternal(id: UUID, internal: Boolean): IO[Unit] =
    tx(sql"update attachment set internal = $internal where id = $id".update.run.void)

  def deleteAttachment(id: UUID): IO[Option[String]] =
    tx(sql"delete from attachment where id = $id returning s3_key".query[String].option)
}
