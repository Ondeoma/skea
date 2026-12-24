package skea.core

import io.circe.Json
import sbirds.shared.{Html, RichDoc}

import java.util.UUID

/** 本文（Tiptap の JSON 文書）の変換（sbirds-lib の RichDoc に、タスクへのリンクと権限ごとのメンションを足したもの）。 */
object RichText extends RichDoc {

  override protected def maxDepth: Int = 60
  override protected def maxNodes: Int = 200000

  /** タスクID のリンク（SKEA-12）。 */
  override protected val atoms: Map[String, RichDoc.Atom] = Map(
    "taskMention" -> RichDoc.Atom(
      html = n =>
        attr(n, "key").as[String].toOption.filter(k => TaskKeys.parse(k).isDefined).map(k =>
          s"""<a class="task-ref" href="/tasks/${Html.escape(k)}">${Html.escape(k)}</a>"""
        ),
      text = n => attr(n, "key").as[String].getOrElse("")
    )
  )

  override protected val groupRoles: Set[String] = Set("r:admin", "r:edit", "r:all")

  private val AttachmentUrl = "/api/attachments/([0-9a-fA-F-]{36})".r

  /** 文書から参照している添付ファイル（/api/attachments/ID の画像・リンク）。 */
  def attachmentRefs(doc: Json): Set[UUID] =
    AttachmentUrl.findAllMatchIn(doc.noSpaces).flatMap(m => uuidOpt(m.group(1))).toSet
}
