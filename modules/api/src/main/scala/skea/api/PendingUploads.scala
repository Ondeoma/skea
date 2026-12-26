package skea.api

import sbirds.http.{Errors, Upload}
import sbirds.shared.AppError

import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import org.http4s.*
import skea.core.*
import skea.db.{HelpStore, TaskCore}
import skea.shared.*

import java.time.Instant
import java.util.UUID

/**
 * 作る前のタスク・問い合わせの説明や、送信する前のコメントに貼ったファイルの一時置き場（表 pending_upload. S3 の uploads/<プロジェクト>/<ID>）.
 * 置いた本人だけが読め、タスクを作ったとき・コメントを送信したときに添付へ移す（ID と S3 のファイルはそのまま）.
 * 使われなかったものは 1 日で消す（コメントの下書きに残っているものは消さない）.
 * 窓口（/api/help/uploads）と、タスクの画面（/api/uploads）で共通.
 */
final class PendingUploads(store: HelpStore, files: Attachments) {
  import PendingUploads.*

  /** 置いて、貼るための情報を返す（url は urlBase/ID）。 */
  def put(userId: UUID, pid: UUID, up: Upload, urlBase: String): IO[Either[AppError, AttachmentDto]] =
    if !files.available then IO.pure(Left(AppError(ErrorCode.AttachmentStorageNotConfigured)))
    else
      for {
        old <- store.purgePending(Some(userId), Instant.now().minusSeconds(86400))
        _ <- files.remove(old)
        usage <- store.pendingUsage(userId)
        res <- if usage._1 >= MaxFiles || usage._2 + up.size > MaxBytes then
          IO.pure(Left(AppError(ErrorCode.HelpPendingTooMany)))
        else {
          val id = UUID.randomUUID()
          val key = s"uploads/$pid/$id"
          files.put(key, up).flatMap(_.fold(IO.pure(Left(AppError(ErrorCode.AttachmentStorageNotConfigured))))(sha =>
            store.addPending(id, userId, pid, key, up.name, up.size, up.contentType, sha) *>
              files.dto(userId, id, up, s"$urlBase/$id").map(Right(_))
          ))
        }
      } yield res

  /** 本人が置いたファイルの中身。 */
  def download(userId: UUID, id: UUID): IO[Response[IO]] =
    store.pending(id, userId).flatMap {
      case Some((key, name, ct)) => files.download(key, name, ct)
      case None => Errors.respond(AppError(ErrorCode.HelpFileNotFound))
    }

  /** 説明に貼った一時置き場のファイル（本人がこのプロジェクトに置いたもの）を探し、説明の URL を添付の URL にする。移す ID も返す。 */
  def adopt(desc: Option[Json], userId: UUID, pid: UUID): IO[(Option[Json], List[UUID])] =
    store.pendingIds(refs(desc), userId, pid).map(ids => (desc.map(toAttachmentUrls(_, ids)), ids))

  /**
   * コメントの本文について adopt と同じことをする。すでにこのタスクの添付になっているもの（送信し直したときなど）は、URL だけを直す。
   * 見つからないファイル（書いている間に削除された添付へのリンクを含む）があれば、欠けたまま送らないようにエラーにする（before は編集する前の本文. 前からあるものは問わない）。
   */
  def adoptComment(doc: Json,
                   userId: UUID,
                   task: TaskCore,
                   before: Option[Json]): IO[Either[AppError, (Json, List[UUID])]] = {
    val ids = refs(Some(doc))
    val linked = attached(doc) -- before.fold(Set.empty)(attached)
    if ids.isEmpty && linked.isEmpty then IO.pure(Right((doc, Nil)))
    else
      (
        store.pendingIds(ids, userId, task.projectId),
        store.attachedIds(ids, task.id),
        store.existingIds(linked.toList)
      ).mapN { (pend, done, existing) =>
        val known = pend ++ done
        if (embedded(doc) -- known -- refs(before)).nonEmpty || (linked -- existing).nonEmpty then
          Left(AppError(ErrorCode.CommentFileMissing))
        else Right((toAttachmentUrls(doc, known), pend))
      }
  }

  /** タスクの添付に移し、移したもの（ID・名前）を返す。 */
  def attach(ids: List[UUID], userId: UUID, taskId: UUID, internal: Boolean = false): IO[List[(UUID, String)]] =
    if ids.isEmpty then IO.pure(Nil) else store.attachPending(ids, userId, taskId, internal)
}

object PendingUploads {

  /** 1 人あたりの上限（数・合計の大きさ）。 */
  val MaxFiles = 30
  val MaxBytes: Long = 300L * 1024 * 1024

  /** 本文に貼った一時置き場の URL（/api/uploads/ID・窓口の /api/help/uploads/ID）。 */
  private val Url = "/api/(?:help/)?uploads/([0-9a-fA-F-]{36})".r

  /** 画像・リンクとして貼ったもの（文字として書いただけの URL は含めない）。 */
  private val Embedded = ("\"(?:src|href)\":\"[^\"]*" + Url.regex).r

  /** 画像・リンクとして貼った、登録済みの添付（このサーバーのものだけ. ほかのサーバーの URL は見ない）。 */
  private val Attached = "\"(?:src|href)\":\"/api/attachments/([0-9a-fA-F-]{36})".r

  private def attached(doc: Json): Set[UUID] =
    Attached.findAllMatchIn(doc.noSpaces).flatMap(m => uuidOpt(m.group(1))).toSet

  private def embedded(doc: Json): Set[UUID] =
    Embedded.findAllMatchIn(doc.noSpaces).flatMap(m => uuidOpt(m.group(1))).toSet

  private def refs(desc: Option[Json]): List[UUID] =
    desc.toList.flatMap(d => Url.findAllMatchIn(d.noSpaces).flatMap(m => uuidOpt(m.group(1)))).distinct

  private def toAttachmentUrls(desc: Json, ids: List[UUID]): Json =
    if ids.isEmpty then desc
    else {
      val set = ids.map(_.toString.toLowerCase).toSet
      io.circe.parser.parse(Url.replaceAllIn(
        desc.noSpaces,
        m =>
          scala.util.matching.Regex.quoteReplacement(
            if set.contains(m.group(1).toLowerCase) then s"/api/attachments/${m.group(1)}" else m.matched
          )
      )).getOrElse(desc)
    }

  private def uuidOpt(s: String): Option[UUID] = scala.util.Try(UUID.fromString(s)).toOption
}
