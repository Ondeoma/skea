package skea.api

import skea.shared.NotificationKind

/** 通知のメールの中身（まとめ方・件名・本文）. */
class NotifyMailSpec extends munit.FunSuite {
  import NotifyMail.*

  private def detail(kind: String, heading: String, changes: List[Change], actor: String = "田中") =
    Detail(
      kind,
      heading,
      List(actor),
      Some("開発"),
      Some("DEV-1"),
      Some("ログインできない"),
      changes,
      None,
      Some("ログインできない"),
      "/tasks/DEV-1",
      Some("t1")
    )

  test("まとめる: 項目ごとに最初の前と最後の後を残し、元に戻った項目は消す. 見出しは変わった先のステータス") {
    val a = detail(
      NotificationKind.Status,
      "DEV-1 が「進行中」になりました",
      List(
        Change("statusId", "ステータス", "作業前", "進行中"),
        Change("title", "タイトル", "ログイン", "ログインできない")
      )
    )
    val b = detail(
      NotificationKind.Updated,
      "DEV-1 が更新されました（担当者・タイトル）",
      List(
        Change("assigneeId", "担当者", "", "鈴木"),
        Change("title", "タイトル", "ログインできない", "ログイン"),
        Change("statusId", "ステータス", "進行中", "完了")
      ),
      actor = "鈴木"
    )
    val m = merge(a, b)
    assertEquals(m.changes, List(Change("statusId", "ステータス", "作業前", "完了"), Change("assigneeId", "担当者", "", "鈴木")))
    assertEquals(m.kind, NotificationKind.Status)
    assertEquals(m.heading, "DEV-1 が「完了」になりました（ほかに 担当者）")
    assertEquals(m.actors, List("田中", "鈴木"))
  }

  test("まとめる: 送る前のコメントの編集は、引用を新しい本文にするだけ") {
    val c = detail(NotificationKind.Comment, "DEV-1 にコメントがありました", Nil).copy(quote = Some("よろしくおねがいしm"))
    val e = detail(
      NotificationKind.Comment,
      "DEV-1 のコメントが編集されました",
      List(
        Change("comment", "コメント", "よろしくおねがいしm", "よろしくお願いします")
      )
    )
    val m = merge(c, e)
    assertEquals(m.heading, "DEV-1 にコメントがありました")
    assertEquals(m.quote, Some("よろしくお願いします"))
    assertEquals(m.changes, Nil)
  }

  test("件名: アプリの名前を頭に、タスクの題名を後ろに付ける") {
    val d = detail(NotificationKind.Status, "DEV-1 が「完了」になりました", Nil)
    assertEquals(subject(d, "Ondeoma 課題管理"), "[Ondeoma 課題管理] DEV-1 が「完了」になりました - ログインできない")
  }

  test("窓口の\"ユーザ\"には、ステータス・タイトル・説明・コメント以外の変更を見せない") {
    val d = detail(
      NotificationKind.Status,
      "h",
      List(
        Change("statusId", "ステータス", "a", "b"),
        Change("assigneeId", "担当者", "", "鈴木"),
        Change("fields.x", "社内メモ", "", "秘密")
      )
    )
    assertEquals(forRequester(d).changes.map(_.field), List("statusId"))
  }

  test("本文: タスクへのリンク・変更の表・ボタン・通知の設定の案内. 窓口のリンクなら「問い合わせを開く」") {
    val d = detail(NotificationKind.Status, "DEV-1 が「完了」になりました", List(Change("statusId", "ステータス", "作業前", "完了")))
    val c = content(d, "課題管理", "https://skea.example.com/")
    val text = c.text
    assert(text.contains("DEV-1 ログインできない\nhttps://skea.example.com/tasks/DEV-1"), text)
    assert(text.contains("プロジェクト: 開発　操作した人: 田中 さん"), text)
    assert(text.contains("ステータス: 作業前 → 完了"), text)
    assert(text.contains("このメールは 課題管理 の通知です"), text)
    assert(c.html("課題管理").contains(">タスクを開く</a>"))
    val h = content(d.copy(link = "/help/t/DEV-1"), "課題管理", "https://skea.example.com").html("課題管理")
    assert(h.contains(">問い合わせを開く</a>"), h)
  }

  test("カスタムフィールドの値を文字にする") {
    import io.circe.Json
    assertEquals(TaskService.plainJson(Json.arr(Json.fromString("A"), Json.fromString("B"))), "A、B")
    assertEquals(TaskService.plainJson(Json.True), "はい")
    assertEquals(TaskService.plainJson(Json.Null), "")
  }
}
