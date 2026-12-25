package skea.shared

import io.circe.*

import java.util.UUID

// ------------------------------------------------------------------ ヘルプデスク

/**
 * ヘルプデスクの設定（プロジェクトの管理者）. guestDomains が空なら、どのメールアドレスでもゲスト登録できる.
 * ヘルプデスクのプロジェクトは、manualSprints でなければ、すべてのタスクを1つのアクティブスプリントに置く（自動で管理）.
 * manualSprints なら、ふつうのスプリント管理（バックログ・計画中のスプリント）を使う. ボードでは完了して doneHideDays 日を過ぎたタスクを出さない.
 * mentionAgents なら、窓口のコメントで"ユーザ"がエージェントもメンションできる（でなければ、そのタスクを見られる"ユーザ"だけ）.
 * requesterClose なら、起票した"ユーザ"が窓口で問い合わせを完了にし、完了したものを再開できる（既定はできる）.
 * requesterEdit なら、起票した"ユーザ"が窓口で問い合わせの件名・本文を編集できる（既定はできない）.
 * requesterDelete なら、起票した"ユーザ"が窓口で問い合わせを削除できる（既定はできない）.
 * requesterCommentEdit・requesterCommentDelete なら、"ユーザ"が窓口で自分のコメントを編集・削除できる（既定はできない.
 * エージェントの分は、プロジェクトの設定の commentEdit・commentDelete）.
 * showWatchers なら、窓口の問い合わせの画面に、ウォッチしているエージェントの名前を出す（既定は出さない）.
 */
final case class HelpdeskSettingsDto(helpdesk: Boolean,
                                     guestSignup: Boolean,
                                     guestDomains: List[String],
                                     groups: List[RequesterGroupDto],
                                     requesters: List[UserBrief],
                                     doneHideDays: Int,
                                     manualSprints: Boolean,
                                     mentionAgents: Boolean = false,
                                     requesterClose: Boolean = true,
                                     requesterEdit: Boolean = false,
                                     requesterDelete: Boolean = false,
                                     requesterCommentEdit: Boolean = false,
                                     requesterCommentDelete: Boolean = false,
                                     showWatchers: Boolean = false) derives Encoder.AsObject, Decoder
final case class HelpdeskSettingsReq(helpdesk: Boolean,
                                     guestSignup: Boolean,
                                     guestDomains: List[String],
                                     doneHideDays: Option[Int] = None,
                                     manualSprints: Option[Boolean] = None,
                                     mentionAgents: Option[Boolean] = None,
                                     requesterClose: Option[Boolean] = None,
                                     requesterEdit: Option[Boolean] = None,
                                     requesterDelete: Option[Boolean] = None,
                                     requesterCommentEdit: Option[Boolean] = None,
                                     requesterCommentDelete: Option[Boolean] = None,
                                     showWatchers: Option[Boolean] = None)
  derives Encoder.AsObject, Decoder

/**
 * メンションの候補（窓口のコメント）. agent ならエージェント、でなければそのタスクを見られる"ユーザ".
 */
final case class MentionOptionDto(id: UUID, name: String, avatarUrl: Option[String], agent: Boolean)
  derives Encoder.AsObject, Decoder

/**
 * "ユーザ"のグループ（プロジェクトごと. 親に共有したタスクは子のメンバーにも見える）.
 * domain はメールのドメイン（空なら親のものを引き継ぐ）. 同じドメインのメールアドレスの"ユーザ"は、自分の問い合わせをこのグループに共有できる.
 * openToAll なら、所属しない"ユーザ"も（ドメインを問わず）このグループに共有できる.
 */
final case class RequesterGroupDto(id: UUID,
                                   parentId: Option[UUID],
                                   name: String,
                                   members: List[UserBrief],
                                   domain: Option[String],
                                   openToAll: Boolean = false)
  derives Encoder.AsObject, Decoder

/** openToAll を省くと、変更のときは今の値のまま（作るときは公開しない）. */
final case class RequesterGroupReq(name: String,
                                   parentId: Option[UUID],
                                   domain: Option[String] = None,
                                   openToAll: Option[Boolean] = None)
  derives Encoder.AsObject, Decoder

/** "ユーザ"のグループの階層の補助（サーバーと画面で共通）. */
object RequesterGroups {
  def normalizeDomain(d: String): String = d.trim.toLowerCase.stripPrefix("@")

  def emailDomain(email: Option[String]): Option[String] =
    email.map(_.trim.toLowerCase).filter(_.contains("@")).map(_.split('@').last).filter(_.nonEmpty)

  /** 実際に効くドメイン（自分に指定がなければ、近い祖先のもの）. */
  def effectiveDomain(gs: List[RequesterGroupDto], g: RequesterGroupDto): Option[String] = {
    def up(x: RequesterGroupDto, seen: Set[UUID]): Option[String] =
      x.domain.filter(_.nonEmpty).orElse(x.parentId.filterNot(seen).flatMap(p => gs.find(_.id == p)).flatMap(pp =>
        up(pp, seen + x.id)
      ))
    up(g, Set.empty)
  }

  /** このメールアドレスの"ユーザ"が共有できるグループ（実効のドメインがメールのドメインと同じものと、所属しないユーザにも公開しているもの）. */
  def shareable(gs: List[RequesterGroupDto], email: Option[String]): List[RequesterGroupDto] = {
    val d = emailDomain(email)
    gs.filter(g => g.openToAll || d.exists(x => effectiveDomain(gs, g).contains(x)))
  }

  /** 「A社 › 経理部」. */
  def path(gs: List[RequesterGroupDto], g: RequesterGroupDto): String = {
    def up(x: RequesterGroupDto, seen: Set[UUID]): List[String] =
      x.name ::
        x.parentId.filterNot(seen).flatMap(p => gs.find(_.id == p)).fold(List.empty[String])(pp => up(pp, seen + x.id))
    up(g, Set.empty).reverse.mkString(" › ")
  }
}
final case class GroupMemberReq(userId: UUID) derives Encoder.AsObject, Decoder

/** タスクの共有先（"ユーザ"のグループと個人）. */
final case class TaskSharesDto(groups: List[RequesterGroupDto], users: List[UserBrief]) derives Encoder.AsObject,
    Decoder

/** 共有先を置き換える. notifyNew なら、新しく見えるようになった人に通知する. watch（省略時は true）なら、その人たちをウォッチャーにも登録する. */
final case class TaskSharesReq(groupIds: List[UUID],
                               userIds: List[UUID],
                               notifyNew: Boolean,
                               watch: Option[Boolean] = None)
  derives Encoder.AsObject, Decoder

/** 窓口: 問い合わせの共有先（グループ）. removable は自分が共有したもの（外せる）. */
final case class HelpShareItemDto(groupId: UUID, name: String, removable: Boolean) derives Encoder.AsObject, Decoder

/** 窓口: 問い合わせの共有先（個人）. removable は自分が共有したもの（外せる）. */
final case class HelpShareUserDto(userId: UUID, name: String, removable: Boolean) derives Encoder.AsObject, Decoder

/**
 * 窓口: 共有先と、自分が共有できるもの（canShare は自分の問い合わせのときだけ）.
 * 共有できるグループは、自分のメールアドレスと同じドメインのもの、自分が入っているもの、所属しないユーザにも公開しているもの.
 * 共有できる人は、自分が入っているグループのほかのメンバー.
 */
final case class HelpSharesDto(current: List[HelpShareItemDto],
                               options: List[HelpShareItemDto],
                               canShare: Boolean,
                               users: List[HelpShareUserDto],
                               userOptions: List[HelpShareUserDto])
  derives Encoder.AsObject, Decoder

/** 自分が共有した先を置き換える. userIds を省くと、個人の共有は変えない. */
final case class HelpSharesReq(groupIds: List[UUID], userIds: Option[List[UUID]] = None) derives Encoder.AsObject,
    Decoder

/** 窓口（/help/KEY）の案内. ログインしていなくても、ゲスト登録を許可していれば名前と説明を返す. role はログインしていて参加済みなら入る. */
final case class HelpPortalDto(projectId: UUID,
                               key: String,
                               name: String,
                               description: String,
                               guestSignup: Boolean,
                               role: Option[String])
  derives Encoder.AsObject, Decoder

/** "ユーザ"に見せるタスク（担当者・ステータス・日付だけ. 作業時間・内部コメント・ラベルなどは出さない）. */
final case class HelpTaskDto(id: UUID,
                             key: String,
                             projectId: UUID,
                             title: String,
                             statusName: String,
                             statusCategory: String,
                             statusColor: String,
                             reporter: Option[UserBrief],
                             assignee: Option[UserBrief],
                             createdAt: Timestamp,
                             updatedAt: Timestamp,
                             mine: Boolean,
                             statusPosition: Int = 0) derives Encoder.AsObject, Decoder
final case class HelpTaskDetailDto(task: HelpTaskDto,
                                   projectKey: String,
                                   projectName: String,
                                   description: Option[Json],
                                   descriptionHtml: String,
                                   comments: List[CommentDto],
                                   attachments: List[AttachmentDto],
                                   sharedWith: List[String],
                                   watching: Boolean,
                                   agent: Boolean,
                                   fields: List[HelpFieldValueDto],
                                   // 窓口で完了にする・再開するボタンを出すか（起票した本人で、プロジェクトの設定で許しているとき）
                                   canClose: Boolean = false,
                                   // 窓口で件名・本文を編集するボタンを出すか（起票した本人で、プロジェクトの設定で許しているとき）
                                   canEdit: Boolean = false,
                                   // 窓口で問い合わせを削除するボタンを出すか（起票した本人で、プロジェクトの設定で許しているとき）
                                   canDelete: Boolean = false,
                                   // 自分のコメントに編集・削除のボタンを出すか（プロジェクトの設定. エージェントと"ユーザ"で別）
                                   canEditComments: Boolean = false,
                                   canDeleteComments: Boolean = false,
                                   // ウォッチしているエージェント（プロジェクトの設定で見せないなら None）
                                   watchers: Option[List[UserBrief]] = None) derives Encoder.AsObject, Decoder

/** 窓口の問い合わせの項目（フォームに出すカスタムフィールド）の値. */
final case class HelpFieldValueDto(name: String, value: Json, kind: String) derives Encoder.AsObject, Decoder

/** 窓口の検索の結果. snippet は説明の一致した部分（キーワードを強調した HTML）, fuzzy はタイプミスを許した一致. */
final case class HelpHitDto(task: HelpTaskDto, snippet: Option[String], fuzzy: Boolean) derives Encoder.AsObject,
    Decoder
final case class HelpSearchResultDto(hits: List[HelpHitDto], total: Int, error: Option[String])
  derives Encoder.AsObject, Decoder

/** 窓口の検索で使える条件（画面の案内・入力の補助）. */
object HelpSearch {
  val keys: List[(String, String)] = List(
    "status:進行中" -> "ステータスの名前",
    "category:todo,in_progress,waiting,done" -> "ステータスの区分（作業前・進行中・待機中・完了）",
    "is:open / is:done" -> "未完了・完了",
    "is:mine / is:shared" -> "自分の問い合わせ・共有されたもの",
    "is:watching" -> "通知を受け取っているもの",
    "assignee:名前 / assignee:none" -> "担当者・未割り当て",
    "reporter:名前" -> "問い合わせた人",
    "created>-7d / updated<2026-12-01" -> "作成日・更新日・完了日（resolved）。today・-7d・-2w・-1m も使える",
    "comment:語 / commented:me" -> "返信の本文・返信した人",
    "field:項目=値" -> "フォームの項目の値（文字は一部、選択肢は一致）",
    "has:attachment / has:comments" -> "添付・返信がある",
    "key:HELP-12" -> "番号",
    "project:HELP,IT" -> "窓口（キーか名前。カンマで複数. 窓口のトップでまたいで探すとき）",
    "-語 / -status:完了" -> "先頭の - で除外",
    "order:-updated,created" -> "並び順（created・updated・resolved・key・title・status・assignee。- で降順）"
  )
}

/**
 * 問い合わせ. groupIds・userIds は作成と同時に共有するグループと人（共有できるものは HelpSharesDto を参照）.
 * onBehalfOf（ID）か onBehalfOfEmail（メール）は代理の起票の依頼者（窓口のエージェントであるエージェント専用アカウントだけが指定できる.
 * 共有の範囲は依頼者のもの）. priority・dueDate は、プロジェクトの設定で窓口のフォームに出しているときだけ使う.
 */
final case class HelpRequestReq(title: String,
                                description: Option[Json],
                                groupIds: Option[List[UUID]] = None,
                                userIds: Option[List[UUID]] = None,
                                fields: Option[Map[String, Json]] = None,
                                onBehalfOf: Option[UUID] = None,
                                onBehalfOfEmail: Option[String] = None,
                                priority: Option[String] = None,
                                dueDate: Option[String] = None) derives Encoder.AsObject, Decoder
