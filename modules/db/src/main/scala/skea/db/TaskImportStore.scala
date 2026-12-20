package skea.db

import sbirds.db.*

import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import doobie.postgres.circe.jsonb.implicits.*
import io.circe.Json

import java.time.Instant
import java.util.UUID

/** 取り込み（CSV・Jira）で使う、元の課題キー・日時・本文の書き換え。 */
trait TaskImportStore extends TxStore {
  this: TaskStore =>

  // ---------------------------------------------------------------- 取り込み元の課題キー

  /** 取り込んだタスクをスプリントに入れる（完了済みのスプリントにも. 取り込みで、元のツールの過去のスプリントを残すため） */
  def setSprints(items: List[(UUID, UUID)]): IO[Unit] =
    if items.isEmpty then IO.unit
    else tx(items.traverse_((task, sprint) => sql"update task set sprint_id = $sprint where id = $task".update.run))

  /** 問い合わせの印を付け直す（取り込み直しで inquiry を書いたとき）。 */
  def setInquiry(items: List[(UUID, Boolean)]): IO[Unit] =
    if items.isEmpty then IO.unit
    else tx(Update[(Boolean, UUID)]("update task set inquiry = ? where id = ?").updateMany(items.map(_.swap))).void

  /** 取り込んだタスクに、元の課題キーを残す。 */
  def setImportRefs(refs: List[(UUID, String)]): IO[Unit] =
    if refs.isEmpty then IO.unit
    else
      tx(Update[(String, UUID)]("update task set import_ref = ? where id = ?").updateMany(refs.map(_.swap))).void

  /** プロジェクトの取り込んだタスク（元の課題キー → タスクのID・キー）。 */
  /** プロジェクトのキーと、使っている番号（番号 → 削除したタスクか）. 取り込みで元の課題キーの番号をそろえるときに確かめる. */
  def numbers(projectId: UUID): IO[(String, Map[Long, Boolean])] = tx(
    for {
      key <- sql"select key from project where id = $projectId".query[String].unique
      ns <- sql"select number, deleted_at is not null from task where project_id = $projectId and number > 0".query[(
        Long,
        Boolean
      )].to[List]
    } yield (key, ns.toMap)
  )

  def importRefs(projectId: UUID): IO[Map[String, (UUID, String)]] = tx(
    sql"""select import_ref, id, key from task
          where project_id = $projectId and import_ref is not null and deleted_at is null
          order by created_at"""
      .query[(String, UUID, String)].to[List].map(_.map((r, id, k) => r -> (id, k)).toMap)
  )

  /** プロジェクトの取り込んだタスクのうち、説明があるもの（ID・説明）。 */
  def importedDescriptions(projectId: UUID, only: Option[Set[UUID]] = None): IO[List[(UUID, Json)]] = tx(
    (fr"""select id, description from task
          where project_id = $projectId and import_ref is not null and deleted_at is null and description is not null""" ++
      only.fold(Fragment.empty)(ids => fr"and id = any(${ids.toArray})")).query[(UUID, Json)].to[List]
  )

  /** 取り込んだコメントを、元の日時で作る（via は import。通知・出来事は出さない. internal なら内部コメント）。 */
  def importComment(taskId: UUID,
                    author: UUID,
                    body: Json,
                    text: String,
                    at: Option[Instant],
                    internal: Boolean = false): IO[Unit] = tx(
    sql"""insert into comment (id, task_id, author_id, body, body_text, via, created_at, updated_at, internal)
          values (${UUID.randomUUID()}, $taskId, $author, $body, $text, 'import', coalesce($at, now()), coalesce($at, now()),
                  $internal)""".update.run
  ).void

  /** タスクのコメント（タスク・日時・本文の平文. すでにあるコメントを足さないために使う）。 */
  def commentKeys(taskIds: Set[UUID]): IO[List[(UUID, Instant, String)]] =
    if taskIds.isEmpty then IO.pure(Nil)
    else
      tx(sql"""select task_id, created_at, body_text from comment
               where task_id = any(${taskIds.toArray}) and deleted_at is null""".query[(
        UUID,
        Instant,
        String
      )].to[List])

  /** タスクの添付（タスク・名前・日時. すでにある添付を足さないために使う）。 */
  def attachmentKeys(taskIds: Set[UUID]): IO[List[(UUID, String, Instant)]] =
    if taskIds.isEmpty then IO.pure(Nil)
    else
      tx(sql"select task_id, file_name, created_at from attachment where task_id = any(${taskIds.toArray})".query[(
        UUID,
        String,
        Instant
      )].to[List])

  /** 取り込んだタスクの添付（タスクのID・添付のID・名前・日時・種類・内部か. 本文に添付を埋め込むときに使う）。 */
  def importedAttachments(projectId: UUID,
                          only: Option[Set[UUID]] = None): IO[List[(UUID, UUID, String, Instant, String, Boolean)]] =
    tx(
      (fr"""select a.task_id, a.id, a.file_name, a.created_at, a.content_type, a.internal
            from attachment a join task t on t.id = a.task_id
            where t.project_id = $projectId and t.import_ref is not null and t.deleted_at is null""" ++
        only.fold(Fragment.empty)(ids => fr"and t.id = any(${ids.toArray})"))
        .query[(UUID, UUID, String, Instant, String, Boolean)].to[List]
    )

  /** プロジェクトの取り込んだコメント（ID・タスクのID・本文・日時・内部か）。 */
  def importedComments(projectId: UUID,
                       only: Option[Set[UUID]] = None): IO[List[(UUID, UUID, Json, Instant, Boolean)]] = tx(
    (fr"""select c.id, c.task_id, c.body, c.created_at, c.internal from comment c join task t on t.id = c.task_id
          where t.project_id = $projectId and c.via = 'import' and c.deleted_at is null and t.deleted_at is null""" ++
      only.fold(Fragment.empty)(ids => fr"and t.id = any(${ids.toArray})"))
      .query[(UUID, UUID, Json, Instant, Boolean)].to[List]
  )

  /** コメントの本文だけを書き換える（取り込みで課題リンクを差し替えるとき。更新日時は変えない）。 */
  def setCommentBody(id: UUID, body: Json, text: String): IO[Unit] =
    tx(sql"update comment set body = $body, body_text = $text where id = $id".update.run.void)

  /** 説明だけを書き換える（取り込みで課題リンクを差し替えるとき。変更の履歴・通知は出さず、更新日時も変えない）。 */
  def setDescription(id: UUID, doc: Json, text: String): IO[Unit] = tx(
    sql"""update task set description = $doc, description_text = $text, version = version + 1
          where id = $id""".update.run
  ).void

  /**
   * 取り込んだタスクの作成・更新・解決の日時を、元の日時にする（作成の出来事の日時も合わせる）。
   * 解決の日時は、完了のステータスで作ったタスクだけに入れる。
   */
  def setImportDates(ds: List[(UUID, Option[Instant], Option[Instant], Option[Instant])]): IO[Unit] =
    tx(ds.filter((_, c, u, r) => c.isDefined || u.isDefined || r.isDefined).traverse_ { (id, c, u, r) =>
      sql"""update task set created_at = coalesce($c, created_at), updated_at = coalesce($u, $c, updated_at),
                  resolved_at = case when resolved_at is null then null else coalesce($r, $u, resolved_at) end
            where id = $id""".update.run *>
        sql"""update task_event set at = coalesce($c, at) where task_id = $id and kind = 'task.created'""".update.run
    })
}
