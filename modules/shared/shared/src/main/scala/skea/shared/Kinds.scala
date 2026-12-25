package skea.shared

// バックエンド(JVM)と画面(Scala.js)の両方で使う API の型。
// 日時は Timestamp（JVM では Instant）、日付は "yyyy-MM-dd" の文字列（Scala.js で java.time を使わないため）。

/** 権限とカテゴリなど、文字列で表す値. */
object Roles {

  /** ヘルプデスクの"ユーザ"（問い合わせする側）. 閲覧以上が"エージェント"（回答する側）. */
  val Requester = "requester"
  val View = "view"
  val Edit = "edit"
  val Admin = "admin"
  val all: List[String] = List(View, Edit, Admin)
  def rank(r: String): Int = r match {
    case Requester => 0
    case View => 1
    case Edit => 2
    case Admin => 3
    case _ => -1
  }

  /** ヘルプデスクのプロジェクトで選べる権限（"ユーザ"を含む）. */
  val withRequester: List[String] = Requester :: all
  def label(r: String): String = r match {
    case Requester => "ユーザ（問い合わせ）"
    case View => "閲覧"
    case Edit => "編集"
    case Admin => "管理"
    case _ => r
  }
}

object StatusCategory {
  val Todo = "todo"
  val InProgress = "in_progress"
  val Waiting = "waiting"
  val Done = "done"
  val all: List[String] = List(Todo, InProgress, Waiting, Done)
  def label(c: String): String = c match {
    case Todo => "作業前"
    case InProgress => "進行中"
    case Waiting => "待機中"
    case Done => "完了"
    case _ => c
  }
}

/** タスクの優先度（rank が大きいほど高い）. */
object Priority {
  val Highest = "highest"
  val High = "high"
  val Medium = "medium"
  val Low = "low"
  val Lowest = "lowest"
  val all: List[String] = List(Highest, High, Medium, Low, Lowest)
  def label(p: String): String = p match {
    case Highest => "最高"
    case High => "高"
    case Medium => "中"
    case Low => "低"
    case Lowest => "最低"
    case _ => p
  }

  /** 色で高さが分かる印（赤 → 橙 → 黄 → 青 → 白）. */
  def icon(p: String): String = p match {
    case Highest => "🔴"
    case High => "🟠"
    case Low => "🔵"
    case Lowest => "⚪"
    case _ => "🟡"
  }
  def rank(p: String): Int = 4 - all.indexOf(p)

  /** 名前・別名（Jira の Highest / Major など）から. */
  def parse(s: String): Option[String] = s.trim.toLowerCase match {
    case "highest" | "最高" | "blocker" | "critical" | "緊急" => Some(Highest)
    case "high" | "高" | "major" | "重要" => Some(High)
    case "medium" | "中" | "normal" | "普通" => Some(Medium)
    case "low" | "低" | "minor" => Some(Low)
    case "lowest" | "最低" | "trivial" => Some(Lowest)
    case _ => None
  }
}

/** タスクの種類. */
object TaskType {
  val Task = "task"
  val Bug = "bug"
  val Story = "story"
  val Epic = "epic"
  val Improvement = "improvement"
  val Investigation = "investigation"
  val all: List[String] = List(Task, Bug, Story, Epic, Improvement, Investigation)
  def label(t: String): String = t match {
    case Task => "タスク"
    case Bug => "バグ"
    case Story => "ストーリー"
    case Epic => "エピック"
    case Improvement => "改善"
    case Investigation => "調査依頼"
    case _ => t
  }
  def icon(t: String): String = t match {
    case Bug => "🐞"
    case Story => "📗"
    case Epic => "⚡"
    case Improvement => "✨"
    case Investigation => "🔍"
    case _ => "✅"
  }
  def parse(s: String): Option[String] = s.trim.toLowerCase match {
    case "task" | "タスク" | "sub-task" | "subtask" | "サブタスク" => Some(Task)
    case "bug" | "バグ" | "不具合" | "defect" => Some(Bug)
    case "story" | "ストーリー" | "user story" => Some(Story)
    case "epic" | "エピック" => Some(Epic)
    case "improvement" | "改善" | "enhancement" | "new feature" | "feature" | "新機能" | "機能" => Some(Improvement)
    case "investigation" | "調査依頼" | "調査" | "research" | "spike" => Some(Investigation)
    case _ => None
  }
}

object FieldKind {
  val Text = "text"
  val Textarea = "textarea"
  val Checkbox = "checkbox"
  val Radio = "radio"
  val Select = "select"

  /** http / https の URL（文字列. 画面ではリンクにする）. */
  val Url = "url"

  /** 日時（タイムゾーン付きの ISO 8601 の文字列. 例 2026-12-11T14:30:00+09:00）. */
  val DateTime = "datetime"
  val all: List[String] = List(Text, Textarea, Url, DateTime, Checkbox, Radio, Select)
  def label(k: String): String = k match {
    case Text => "テキスト"
    case Textarea => "複数行テキスト"
    case Checkbox => "チェックボックス"
    case Radio => "ラジオボタン"
    case Select => "選択肢"
    case Url => "URL"
    case DateTime => "日時"
    case _ => k
  }
  def hasOptions(k: String): Boolean = k == Checkbox || k == Radio || k == Select

  /** 文字を書くフィールド（「コミットのリンクにも使う」を選べる）. */
  def isText(k: String): Boolean = k == Text || k == Textarea
}

object LinkKind {
  val Relates = "relates"
  val Blocks = "blocks"
  val IsBlockedBy = "is_blocked_by"
  val Duplicates = "duplicates"
  val IsDuplicatedBy = "is_duplicated_by"
  val Clones = "clones"
  val Web = "web"
  val taskKinds: List[String] = List(Relates, Blocks, IsBlockedBy, Duplicates, IsDuplicatedBy, Clones)
  def label(k: String): String = k match {
    case Relates => "関連"
    case Blocks => "ブロックしている"
    case IsBlockedBy => "ブロックされている"
    case Duplicates => "重複している"
    case IsDuplicatedBy => "重複されている"
    case Clones => "複製元"
    case Web => "Webリンク"
    case _ => k
  }

  /** 相手側から見たリンクの種類. */
  def inverse(k: String): String = k match {
    case Blocks => IsBlockedBy
    case IsBlockedBy => Blocks
    case Duplicates => IsDuplicatedBy
    case IsDuplicatedBy => Duplicates
    case other => other
  }
}

object NotificationKind {
  val Mention = "mention"
  val Assigned = "assigned"
  val Comment = "comment"
  val Updated = "updated"
  val Status = "status"
  val Due = "due"
  val Automation = "automation"

  /** ヘルプデスク: 新しい問い合わせ（エージェントへ）と、タスクの共有（"ユーザ"へ）. */
  val Request = "request"
  val Shared = "shared"
  val all: List[String] = List(Mention, Assigned, Comment, Updated, Status, Due, Automation, Request, Shared)
  def label(k: String): String = k match {
    case Mention => "メンション"
    case Assigned => "担当"
    case Comment => "コメント"
    case Updated => "更新"
    case Status => "ステータス"
    case Due => "期限"
    case Automation => "自動化"
    case Request => "問い合わせ"
    case Shared => "共有"
    case _ => k
  }
}

object ApiScope {
  val Read = "read"
  val Write = "write"
  val Admin = "admin"
  val all: List[String] = List(Read, Write, Admin)
  def label(s: String): String = s match {
    case Read => "参照"
    case Write => "作成・更新・削除"
    case Admin => "管理"
    case _ => s
  }
}

/** Webhook・自動化で使うイベント名. */
object EventKind {
  val TaskCreated = "task.created"
  val TaskUpdated = "task.updated"
  val TaskDeleted = "task.deleted"

  /** 別のプロジェクトへの移動（元と先の両方のプロジェクトで出す. 元のプロジェクトのものには task が無い）. */
  val TaskTransferred = "task.transferred"
  val StatusChanged = "task.status_changed"
  val CommentAdded = "comment.added"
  val CommentUpdated = "comment.updated"
  val CommentDeleted = "comment.deleted"
  val WorklogAdded = "worklog.added"
  val SprintCreated = "sprint.created"
  val SprintStarted = "sprint.started"
  val SprintCompleted = "sprint.completed"
  val CommitLinked = "commit.linked"
  val PullLinked = "pull.linked"
  val PullMerged = "pull.merged"
  val AttachmentAdded = "attachment.added"
  val all: List[String] = List(
    TaskCreated,
    TaskUpdated,
    TaskDeleted,
    TaskTransferred,
    StatusChanged,
    CommentAdded,
    CommentUpdated,
    CommentDeleted,
    WorklogAdded,
    SprintCreated,
    SprintStarted,
    SprintCompleted,
    CommitLinked,
    PullLinked,
    PullMerged,
    AttachmentAdded
  )
  def label(k: String): String = k match {
    case TaskCreated => "タスクの作成"
    case TaskUpdated => "タスクの更新"
    case TaskDeleted => "タスクの削除"
    case TaskTransferred => "別のプロジェクトへの移動"
    case StatusChanged => "ステータスの変更"
    case CommentAdded => "コメントの追加"
    case CommentUpdated => "コメントの編集"
    case CommentDeleted => "コメントの削除"
    case WorklogAdded => "作業時間の記録"
    case SprintCreated => "スプリントの作成"
    case SprintStarted => "スプリントの開始"
    case SprintCompleted => "スプリントの完了"
    case CommitLinked => "コミットのリンク"
    case PullLinked => "プルリクエストのリンク"
    case PullMerged => "プルリクエストのマージ"
    case AttachmentAdded => "添付ファイルの追加"
    case _ => k
  }
}
