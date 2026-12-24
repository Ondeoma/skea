package skea.api

import sbirds.shared.AppError

import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import skea.core.*
import skea.db.*
import skea.shared.*

import java.util.UUID

/** コメントのリアクション（タスクの画面と窓口で共通）。コメントを見られるかは、呼ぶ側で確かめる。 */
final class CommentReactions(tasks: TaskStore, emoji: EmojiStore) {

  /** 付ける・外し、そのコメントのリアクションを返す（絵文字 1 つか、登録したカスタム絵文字）。 */
  def react(s: AuthSession,
            task: TaskCore,
            commentId: UUID,
            name: Option[String],
            on: Boolean): IO[Either[AppError, List[ReactionDto]]] =
    usable(name, on).flatMap {
      case None => IO.pure(Left(AppError(ErrorCode.ReactionEmojiInvalid)))
      case Some(_) if !s.canWrite => IO.pure(Left(AppError(ErrorCode.ApiKeyReadOnly)))
      case Some(e) =>
        tasks.react(commentId, s.user.id, e, on) *>
          tasks.event(
            task.projectId,
            Some(task.id),
            Some(s.user.id),
            s.viaString,
            "comment.reacted",
            Json.obj("commentId" -> commentId.asJson)
          ) *>
          tasks.comment(commentId).map(c => Right(c.map(_.reactions).getOrElse(Nil)))
    }

  /** 絵文字 1 つ（選ぶ欄の検索で出る、分類にない絵文字も）か、登録済みのカスタム絵文字（:名前:）だけ。外すときは何でも外せる。 */
  private def usable(name: Option[String], on: Boolean): IO[Option[String]] = name match {
    case Some(e) if !on || Reactions.all.contains(e) || sbirds.shared.Emoji.isOne(e) => IO.pure(Some(e))
    case Some(e) => Reactions.customName(e).flatTraverse(n => emoji.find(n).map(_.map(_ => e)))
    case None => IO.pure(None)
  }
}
