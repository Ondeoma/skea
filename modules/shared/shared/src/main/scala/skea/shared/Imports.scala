package skea.shared

import io.circe.*
import io.circe.derivation.{Configuration, ConfiguredDecoder}

// ------------------------------------------------------------------ 取り込み（CSV・Jira）

/**
 * 取り込む1行. ref は元のID（Jira の課題キーなど. parentRef で親子をつなぐ）. 名前・ラベル・スプリントは名前で探す.
 * key は元の課題キー（説明の中の課題リンクを、取り込んだタスクへのリンクに差し替えるのに使う. なければ ref がキーの形ならそれを使う）.
 * comments はコメント（Jira の書き出しの「日時;作成者;本文」の文字列か、{at, author, body, internal}）.
 * attachments は添付ファイル（「日時;作成者;名前;URL」の文字列か、{url, name, at, author, internal}）.
 * fields はカスタムフィールド（名前か ID → 値. 選択肢は選択肢の文字、チェックボックスは配列か「, 」区切り、日時は Jira の日時の書式も読む）.
 * shareGroups・shareUsers はヘルプデスクの共有先（グループの名前・「親 › 子」・ID と、"ユーザ"の名前・メール・ID. 通知は出さない）.
 * inquiry はヘルプデスクの問い合わせの印（省けば、ヘルプデスクのプロジェクトで報告者がエージェントでないとき問い合わせにする）.
 * すでに取り込んだ課題（同じ元の課題キー）の行は、タスクを作り直さず、まだないコメントと添付ファイルだけを足す
 * （inquiry を書いたときは、問い合わせの印も直す）.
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
                           comments: List[ImportComment] = Nil,
                           created: Option[String] = None,
                           updated: Option[String] = None,
                           resolved: Option[String] = None,
                           attachments: List[ImportAttachment] = Nil,
                           fields: Map[String, Json] = Map.empty,
                           shareGroups: List[String] = Nil,
                           shareUsers: List[String] = Nil,
                           inquiry: Option[Boolean] = None) derives Encoder.AsObject
object ImportRow {
  private given Configuration = Configuration.default.withDefaults
  given Decoder[ImportRow] = ConfiguredDecoder.derived[ImportRow]
}

/**
 * 取り込むコメント. raw なら body は Jira の書き出しの「日時;作成者;本文」（JSON では文字列で書く）.
 * internal なら内部コメント（ヘルプデスクの"ユーザ"には見せない）. at は日時（Jira の書式・ISO 8601）.
 */
final case class ImportComment(body: String,
                               at: Option[String] = None,
                               author: Option[String] = None,
                               internal: Boolean = false,
                               raw: Boolean = false) {

  /** 作成者の名前（raw なら「日時;作成者;本文」の 2 つ目）. */
  def authorName: Option[String] = (if raw then
                                      body.split(";", 3) match {
                                        case Array(_, a, _) => Some(a)
                                        case _ => None
                                      }
                                    else author).map(_.trim).filter(_.nonEmpty)
}
object ImportComment {
  def raw(s: String): ImportComment = ImportComment(s, raw = true)
  private given Configuration = Configuration.default.withDefaults
  private val obj: Decoder[ImportComment] = ConfiguredDecoder.derived[ImportComment]
  given Decoder[ImportComment] = Decoder.decodeString.map(raw).or(obj)
  given Encoder[ImportComment] = Encoder.instance { c =>
    if c.raw then Json.fromString(c.body)
    else
      Json.obj(
        "body" -> Json.fromString(c.body),
        "at" -> c.at.fold(Json.Null)(Json.fromString),
        "author" -> c.author.fold(Json.Null)(Json.fromString),
        "internal" -> Json.fromBoolean(c.internal)
      ).dropNullValues
  }
}

/**
 * 取り込む添付ファイル. raw なら url は Jira の書き出しの「日時;作成者;名前;URL」（JSON では文字列で書く）.
 * internal なら内部の添付（ヘルプデスクのエージェントだけに見える）.
 */
final case class ImportAttachment(url: String,
                                  name: Option[String] = None,
                                  at: Option[String] = None,
                                  author: Option[String] = None,
                                  internal: Boolean = false,
                                  raw: Boolean = false)
object ImportAttachment {
  def raw(s: String): ImportAttachment = ImportAttachment(s, raw = true)
  private given Configuration = Configuration.default.withDefaults
  private val obj: Decoder[ImportAttachment] = ConfiguredDecoder.derived[ImportAttachment]
  given Decoder[ImportAttachment] = Decoder.decodeString.map(raw).or(obj)
  given Encoder[ImportAttachment] = Encoder.instance { a =>
    if a.raw then Json.fromString(a.url)
    else
      Json.obj(
        "url" -> Json.fromString(a.url),
        "name" -> a.name.fold(Json.Null)(Json.fromString),
        "at" -> a.at.fold(Json.Null)(Json.fromString),
        "author" -> a.author.fold(Json.Null)(Json.fromString),
        "internal" -> Json.fromBoolean(a.internal)
      ).dropNullValues
  }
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
                           newPeople: Map[String, String] = Map.empty,
                           keepNumbers: Boolean = false) derives Encoder.AsObject
object ImportReq {
  private given Configuration = Configuration.default.withDefaults
  given Decoder[ImportReq] = ConfiguredDecoder.derived[ImportReq]
}

/**
 * links は張った課題のリンクの数、rewritten は課題リンクを差し替えた説明・コメントの数（前に取り込んだタスクの分も含む）、
 * comments は取り込んだコメントの数（internalComments はそのうちの内部コメント）、attachments は取り込んだ添付ファイルの数.
 * appended は、すでに取り込んだタスクにコメント・添付ファイルを足した行の数. skipped は、すでにあったので足さなかったコメント・添付ファイルの数.
 * unresolved は、解決できなかったものごとの行番号（"people"・"fields"・"shareGroups"・"shareUsers"）.
 * embedded は、説明・コメントの添付の画像・リンクを、付いている添付への埋め込みにした数（すでに付いていた添付の分も含む）.
 * 確認（dryRun）では、comments・internalComments・attachments は取り込む予定の数.
 */
final case class ImportResultDto(created: Int,
                                 keys: Map[String, String],
                                 warnings: List[String],
                                 links: Int = 0,
                                 rewritten: Int = 0,
                                 comments: Int = 0,
                                 attachments: Int = 0,
                                 internalComments: Int = 0,
                                 appended: Int = 0,
                                 skipped: Int = 0,
                                 unresolved: Map[String, List[Int]] = Map.empty,
                                 embedded: Int = 0) derives Encoder.AsObject
object ImportResultDto {
  private given Configuration = Configuration.default.withDefaults
  given Decoder[ImportResultDto] = ConfiguredDecoder.derived[ImportResultDto]
}

/** 前に取り込んだ分の、添付の埋め込みの直しの結果（embedded は埋め込んだ数、documents は書き換えた説明・コメントの数）. */
final case class ImportEmbedResultDto(embedded: Int, documents: Int) derives Encoder.AsObject, Decoder
