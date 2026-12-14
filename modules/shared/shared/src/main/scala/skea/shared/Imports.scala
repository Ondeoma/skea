package skea.shared

import io.circe.*
import io.circe.derivation.{Configuration, ConfiguredDecoder}

// ------------------------------------------------------------------ 取り込み（CSV・Jira）

/**
 * 取り込む1行. ref は元のID（Jira の課題キーなど. parentRef で親子をつなぐ）. 名前・ラベル・スプリントは名前で探す.
 * key は元の課題キー（説明の中の課題リンクを、取り込んだタスクへのリンクに差し替えるのに使う. なければ ref がキーの形ならそれを使う）.
 * comments はコメント（Jira の書き出しの「日時;作成者;本文」か、本文だけ）.
 */
final case class ImportRow(title: String,
                           ref: Option[String] = None,
                           description: Option[String] = None,
                           status: Option[String] = None,
                           assignee: Option[String] = None,
                           reporter: Option[String] = None,
                           labels: List[String] = Nil,
                           startDate: Option[String] = None,
                           dueDate: Option[String] = None,
                           parentRef: Option[String] = None,
                           sprint: Option[String] = None,
                           priority: Option[String] = None,
                           taskType: Option[String] = None,
                           key: Option[String] = None,
                           links: List[ImportLink] = Nil,
                           comments: List[String] = Nil,
                           created: Option[String] = None,
                           updated: Option[String] = None,
                           resolved: Option[String] = None,
                           attachments: List[String] = Nil) derives Encoder.AsObject
object ImportRow {
  private given Configuration = Configuration.default.withDefaults
  given Decoder[ImportRow] = ConfiguredDecoder.derived[ImportRow]
}

/** 課題どうしのリンク. kind は LinkKind のタスクの種類、ref は相手の元の課題キー. inward なら相手からこの課題へのリンク. */
final case class ImportLink(kind: String, ref: String, inward: Boolean = false) derives Encoder.AsObject
object ImportLink {
  private given Configuration = Configuration.default.withDefaults
  given Decoder[ImportLink] = ConfiguredDecoder.derived[ImportLink]

  private val JiraColumn =
    """(?i)^\s*(inward|outward|内向き|外向き|インワード|アウトワード)\S*\s*(?:issue\s*link|課題リンク)?\s*\((.+)\)\s*$""".r

  /** Jira の書き出しの「Outward issue link (Blocks)」などの見出しから、リンクの種類と向き. */
  def jiraColumn(header: String): Option[(String, Boolean)] = header match {
    case JiraColumn(dir, name) =>
      val n = name.toLowerCase
      val kind =
        if n.contains("block") then LinkKind.Blocks
        else if n.contains("duplicat") then LinkKind.Duplicates
        else if n.contains("clon") then LinkKind.Clones
        else LinkKind.Relates
      val d = dir.toLowerCase
      Some((kind, d == "inward" || d.startsWith("内") || d.startsWith("イン")))
    case _ => None
  }
}

/**
 * 添付ファイルを Jira から取るための認証（保存しない）. site は Jira の URL（https://example.atlassian.net）.
 * email があれば Basic 認証（Jira Cloud の API トークン）、なければ Bearer（Jira Server・Data Center の個人用アクセストークン）.
 */
final case class JiraAuth(site: String, email: Option[String] = None, token: String) derives Encoder.AsObject
object JiraAuth {
  private given Configuration = Configuration.default.withDefaults
  given Decoder[JiraAuth] = ConfiguredDecoder.derived[JiraAuth]
}

/**
 * dryRun なら作らずに確認だけする. keyField は元の課題キーを残すカスタムフィールドの名前（なければ作る）.
 * jira があれば、添付ファイルを Jira から取って付ける.
 */
/**
 * people: 取り込む元の人の名前（担当者・報告者・コメントの作成者）→ メンバーのユーザー ID（空文字なら空にする）. 載っていない名前は、名前かメールで探す.
 * jiraMarkup: 説明・コメントを Jira の記法として読む（Jira の書き出し. false なら Markdown 風）
 * newPeople: ここにいない人の元の名前 → 作る利用者の名前. ログインできない（無効な）利用者として作り、担当者・報告者・コメントの作成者にする. people より優先する
 */
final case class ImportReq(rows: List[ImportRow],
                           dryRun: Boolean,
                           keyField: Option[String] = None,
                           jira: Option[JiraAuth] = None,
                           people: Map[String, String] = Map.empty,
                           jiraMarkup: Boolean = false,
                           newPeople: Map[String, String] = Map.empty) derives Encoder.AsObject
object ImportReq {
  private given Configuration = Configuration.default.withDefaults
  given Decoder[ImportReq] = ConfiguredDecoder.derived[ImportReq]
}

/** links は張った課題のリンクの数、rewritten は課題リンクを差し替えた説明・コメントの数（前に取り込んだタスクの分も含む）、comments は取り込んだコメントの数、attachments は取り込んだ添付ファイルの数. */
final case class ImportResultDto(created: Int,
                                 keys: Map[String, String],
                                 warnings: List[String],
                                 links: Int = 0,
                                 rewritten: Int = 0,
                                 comments: Int = 0,
                                 attachments: Int = 0) derives Encoder.AsObject, Decoder
