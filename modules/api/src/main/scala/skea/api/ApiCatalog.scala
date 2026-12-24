package skea.api

/** REST API の一覧（MCP の list_api_endpoints と GET /api/endpoints）。 */
object ApiCatalog {

  final case class Endpoint(method: String, path: String, description: String)
  val all: List[Endpoint] = List(
    Endpoint("GET", "/api/me", "自分の情報"),
    Endpoint("PATCH", "/api/me", "自分の名前・タイムゾーンを変える {name?, timezone?}"),
    Endpoint("GET", "/api/me/notify-prefs", "通知の種類ごとのメール送信の設定"),
    Endpoint("PUT", "/api/me/notify-prefs", "通知のメール設定を変える [{kind, email}]"),
    Endpoint("GET", "/api/users?q=", "ユーザーを探す"),
    Endpoint("GET", "/api/projects", "見られるプロジェクトの一覧（?archived=true でアーカイブも）"),
    Endpoint("GET", "/api/help/projects", "参加している窓口（ヘルプデスクのプロジェクト）の一覧 [{projectId, key, name, role}]"),
    Endpoint("GET", "/api/help/projects/{projectId}/form", "窓口の新しい問い合わせで入力するカスタムフィールド"),
    Endpoint("GET", "/api/help/projects/{projectId}/form-layout", "窓口の新しい問い合わせの項目の並び（キーの一覧）"),
    Endpoint("GET", "/api/help/projects/{projectId}/share-options", "問い合わせを共有できるグループ"),
    Endpoint("GET", "/api/help/projects/{projectId}/share-user-options", "問い合わせを個人で共有できる人（同じグループの人）"),
    Endpoint(
      "POST",
      "/api/help/projects/{projectId}/tasks",
      "問い合わせを作る（ユーザ（問い合わせ）として起票。担当者は窓口のリーダー） {title, description?（Markdown か文書）, fields?: {フィールドID: 値}, groupIds?, userIds?, onBehalfOf?: 依頼者のID, onBehalfOfEmail?: 依頼者のメール}（onBehalfOf* は代理の起票で、窓口のエージェントであるエージェント専用アカウントだけ）"
    ),
    Endpoint("GET", "/api/help/projects/{projectId}/tasks", "窓口で見える問い合わせの一覧（自分のものと共有されたもの）"),
    Endpoint("GET", "/api/help/tasks/{key}", "問い合わせの詳細（窓口で見える範囲）"),
    Endpoint("GET", "/api/help/projects/{projectId}/search?q=&limit=&offset=", "窓口の中で問い合わせを探す（自分に見えるもの。エージェントはすべて）"),
    Endpoint("GET", "/api/help/search?q=&limit=&offset=", "参加しているすべての窓口をまたいで問い合わせを探す（エージェントの窓口はすべて、ユーザの窓口は自分に見えるもの）"),
    Endpoint(
      "PATCH",
      "/api/help/tasks/{key}",
      "自分の問い合わせの件名・本文を変える {title?, description?}（プロジェクトの設定で許しているとき）"
    ),
    Endpoint("POST", "/api/help/tasks/{key}/comments", "問い合わせにコメントする {body}"),
    Endpoint("PUT", "/api/help/tasks/{key}/comments/{commentId}", "窓口で自分のコメントを編集 {body}（プロジェクトの設定で許しているとき）"),
    Endpoint("DELETE", "/api/help/tasks/{key}/comments/{commentId}", "窓口で自分のコメントを削除（プロジェクトの設定で許しているとき）"),
    Endpoint("POST", "/api/help/tasks/{key}/comments/{commentId}/reactions", "窓口でコメントにリアクション {emoji}"),
    Endpoint("DELETE", "/api/help/tasks/{key}/comments/{commentId}/reactions?emoji={emoji}", "窓口でリアクションを外す"),
    Endpoint("GET", "/api/help/tasks/{key}/mention-options", "問い合わせのコメントでメンションできる人"),
    Endpoint(
      "GET",
      "/api/help/projects/{projectId}/mention-options",
      "問い合わせを作るときにメンションできる人（共有すると届く同じグループの人・許されたエージェント）"
    ),
    Endpoint("PUT", "/api/help/tasks/{key}/shares", "自分の問い合わせの共有先を置き換える {groupIds, userIds?}"),
    Endpoint("POST", "/api/projects", "プロジェクトを作る（管理者） {key, name, description?}"),
    Endpoint("GET", "/api/projects/by-key/{key}", "キーでプロジェクトを取得"),
    Endpoint("GET", "/api/projects/{projectId}/meta", "プロジェクトの設定一式（ステータス・ラベル・スプリント・カスタムフィールド・メンバー）"),
    Endpoint(
      "PATCH",
      "/api/projects/{projectId}",
      "プロジェクトを変える {name?, description?, leadId?, archived?, commentFold?, commentEdit?, commentDelete?}（commentEdit・commentDelete はメンバーが自分のコメントを編集・削除できるか）"
    ),
    Endpoint("DELETE", "/api/projects/{projectId}", "プロジェクトを削除する（管理者）"),
    Endpoint("GET", "/api/projects/{projectId}/members", "メンバーと権限"),
    Endpoint("PUT", "/api/projects/{projectId}/members", "メンバーの権限を設定 {userId, role: view|edit|admin}"),
    Endpoint("DELETE", "/api/projects/{projectId}/members/{userId}", "メンバーを外す"),
    Endpoint("GET", "/api/projects/{projectId}/groups", "グループの権限"),
    Endpoint("PUT", "/api/projects/{projectId}/groups", "グループの権限を設定 {groupName, role}"),
    Endpoint("GET", "/api/projects/{projectId}/audience", "プロジェクトを閲覧できるユーザー（担当者の候補）"),
    Endpoint("GET", "/api/projects/{projectId}/requesters", "ヘルプデスクのユーザ（問い合わせ）だけの人（報告者の候補. 管理者だけ）"),
    Endpoint(
      "POST",
      "/api/projects/{projectId}/statuses",
      "ステータスを追加 {name, category: todo|in_progress|waiting|done, color?}"
    ),
    Endpoint("PUT", "/api/projects/{projectId}/statuses/{statusId}", "ステータスを変える"),
    Endpoint("PUT", "/api/projects/{projectId}/statuses/order", "ステータスの並び順 {ids}"),
    Endpoint("DELETE", "/api/projects/{projectId}/statuses/{statusId}?moveTo={statusId}", "ステータスを削除（タスクは moveTo へ）"),
    Endpoint("POST", "/api/projects/{projectId}/labels", "ラベルを追加 {name, color?}"),
    Endpoint("PUT", "/api/projects/{projectId}/labels/{labelId}", "ラベルを変える"),
    Endpoint("DELETE", "/api/projects/{projectId}/labels/{labelId}", "ラベルを削除"),
    Endpoint(
      "POST",
      "/api/projects/{projectId}/fields",
      "カスタムフィールドを追加 {name, kind: text|textarea|url|datetime|checkbox|radio|select, options, required}"
    ),
    Endpoint(
      "PUT",
      "/api/projects/{projectId}/form-layout",
      "作成フォームと窓口の新しい問い合わせの項目の並び {task: [キー], help: [キー]}（キーは title・description などと field:<ID>。作成フォームの more より後ろは「詳細」に畳む。空は既定。並びはプロジェクトの meta の layout）"
    ),
    Endpoint("PUT", "/api/projects/{projectId}/fields/{fieldId}", "カスタムフィールドを変える"),
    Endpoint("DELETE", "/api/projects/{projectId}/fields/{fieldId}", "カスタムフィールドを削除"),
    Endpoint("GET", "/api/projects/{projectId}/sprints?closed=true", "スプリントの一覧"),
    Endpoint("POST", "/api/projects/{projectId}/sprints", "スプリントを作る {name, goal?, startDate?, endDate?}"),
    Endpoint("PUT", "/api/projects/{projectId}/sprints/{sprintId}", "スプリントを変える"),
    Endpoint("POST", "/api/projects/{projectId}/sprints/{sprintId}/start", "スプリントを開始"),
    Endpoint(
      "POST",
      "/api/projects/{projectId}/sprints/{sprintId}/complete",
      "スプリントを完了 {moveTo?: 未完了タスクの移動先スプリントID（なければバックログ）}"
    ),
    Endpoint("DELETE", "/api/projects/{projectId}/sprints/{sprintId}", "スプリントを削除"),
    Endpoint("GET", "/api/projects/{projectId}/board", "カンバン（アクティブなスプリントのタスク）"),
    Endpoint("GET", "/api/projects/{projectId}/backlog", "バックログ（スプリントとタスク）"),
    Endpoint("GET", "/api/projects/{projectId}/gantt?done=true", "ガントチャート（タスク・依存関係・マイルストーン）"),
    Endpoint("POST", "/api/projects/{projectId}/milestones", "マイルストーン（ガントの目印）を追加 {name, date, color?}"),
    Endpoint("PUT", "/api/projects/{projectId}/milestones/{milestoneId}", "マイルストーンを変更 {name, date, color?}"),
    Endpoint("DELETE", "/api/projects/{projectId}/milestones/{milestoneId}", "マイルストーンを削除"),
    Endpoint("GET", "/api/projects/{projectId}/changes?since={eventId}", "変更の取得（画面の同期）"),
    Endpoint("GET", "/api/projects/{projectId}/activity", "最近の活動"),
    Endpoint(
      "POST",
      "/api/projects/{projectId}/tasks",
      "タスクを作る {title, description?, statusId?, sprintId?, assigneeId?, parentId?, startDate?, dueDate?, labelIds?, fields?, priority?, taskType?}"
    ),
    Endpoint(
      "POST",
      "/api/projects/{projectId}/uploads",
      "作る前のタスクの説明・送信する前のコメントに貼るファイルを一時置き場に置く（multipart. 返る url を本文に貼ると、作ったとき・送信したときにタスクの添付になる. 使わなければ 1 日で消える）"
    ),
    Endpoint("GET", "/api/uploads/{uploadId}", "一時置き場のファイル（置いた本人だけ）"),
    Endpoint("GET", "/api/tasks/{taskIdOrKey}", "タスクの詳細"),
    Endpoint("POST", "/api/tasks/lookup", "タスクIDのタイトル・種類・状態をまとめて読む {keys: [SKEA-1, …]}（100件まで）"),
    Endpoint(
      "PATCH",
      "/api/tasks/{taskId}",
      "タスクを変える（変えるキーだけ。title, description, statusId, sprintId, assigneeId, reporterId, parentId, startDate, dueDate, labelIds, fields, priority, taskType, version）"
    ),
    Endpoint("DELETE", "/api/tasks/{taskId}", "タスクを削除（サブタスクも）"),
    Endpoint(
      "POST",
      "/api/tasks/{taskId}/move",
      "カンバン・バックログでの移動 {statusId?, sprintId?, toBacklog?, afterId?, beforeId?}"
    ),
    Endpoint(
      "GET",
      "/api/tasks/{taskId}/transfer?projectId=…",
      "別のプロジェクトへ移すと変わること（作るラベル・引き継げないフィールドなど）"
    ),
    Endpoint(
      "POST",
      "/api/tasks/{taskId}/transfer",
      "別のプロジェクトへ移す {projectId, statusId?, version?}（サブタスクも。キーは新しくなり、前のキーでも開ける。" +
        "ふつうのプロジェクトから窓口へ移すと、それまでのコメント・添付はすべて内部になる）"
    ),
    Endpoint("POST", "/api/tasks/bulk", "一括更新 {taskIds, patch, addLabelIds?, removeLabelIds?}"),
    Endpoint("POST", "/api/tasks/bulk-delete", "一括削除 {taskIds}（子タスクも消える）"),
    Endpoint("GET", "/api/tasks/{taskId}/history", "変更履歴"),
    Endpoint("POST", "/api/tasks/{taskId}/watch", "ウォッチする（DELETE で解除）"),
    Endpoint("POST", "/api/tasks/{taskId}/watchers", "ウォッチャーを追加 {userId}"),
    Endpoint("POST", "/api/tasks/{taskId}/links", "リンクを追加 {kind, targetKey?} または {url, title?}"),
    Endpoint("DELETE", "/api/tasks/{taskId}/links/{linkId}", "リンクを削除"),
    Endpoint("POST", "/api/tasks/{taskId}/dependencies", "先行タスクを設定（ガント） {predecessorKey, kind?: fs|ss|ff|sf}"),
    Endpoint("DELETE", "/api/tasks/{taskId}/dependencies/{predecessorId}", "先行タスクを外す"),
    Endpoint("GET", "/api/tasks/{taskId}/worklogs", "作業時間"),
    Endpoint("POST", "/api/tasks/{taskId}/worklogs", "作業時間を記録 {workDate, minutes, note?}"),
    Endpoint("PUT", "/api/worklogs/{worklogId}", "作業時間を変える"),
    Endpoint("DELETE", "/api/worklogs/{worklogId}", "作業時間を削除"),
    Endpoint("GET", "/api/worklogs?from=&to=&projectId=&userId=", "作業時間の一覧（日次の集計用）"),
    Endpoint("GET", "/api/tasks/{taskId}/comments", "コメント"),
    Endpoint(
      "POST",
      "/api/tasks/{taskId}/comments",
      "コメントを追加 {body: Tiptap の文書 または Markdown の文字列, internal?, createdAt?, author?, notify?}" +
        "（createdAt・author〈ID・名前・メール〉・notify: false は、プロジェクトの管理者だけ. 監査ログに残る）"
    ),
    Endpoint("POST", "/api/comments/{commentId}/reactions", "コメントにリアクション {emoji}（👍 ❤️ 😄 🎉 🙏 👀 🚀 ✅ 🤔 😢 👏 🔥）"),
    Endpoint("DELETE", "/api/comments/{commentId}/reactions?emoji={emoji}", "リアクションを外す"),
    Endpoint("GET", "/api/projects/{projectId}/templates", "タスクのテンプレート"),
    Endpoint(
      "POST",
      "/api/projects/{projectId}/templates",
      "テンプレートを作る {name, title, description?, statusId?, assigneeId?, labelIds?, fields?, subtasks?: [タイトル], dueInDays?, priority?, taskType?}"
    ),
    Endpoint("GET", "/api/me/templates", "自分用（個人）のテンプレート"),
    Endpoint(
      "POST",
      "/api/me/templates",
      "自分用のテンプレートを作る {name, title, description?, assigneeId?, subtasks?, dueInDays?, priority?, taskType?}"
    ),
    Endpoint(
      "POST",
      "/api/templates/{templateId}/tasks?activeSprint=true&projectId=…",
      "テンプレートからタスク（とサブタスク）を作る（自分用のテンプレートは projectId で作成先を指定）"
    ),
    Endpoint("GET", "/api/projects/{projectId}/recurring", "繰り返しタスク"),
    Endpoint(
      "POST",
      "/api/projects/{projectId}/recurring",
      "繰り返しタスクを追加 {templateId, frequency: daily|weekly|monthly, weekday?: 1-7, monthday?: 1-31, activeSprint, enabled, startDate?}"
    ),
    Endpoint(
      "POST",
      "/api/projects/{projectId}/import",
      "タスクの取り込み（管理者） {rows: [{title, ref?, key?, parentRef?, description?, status?, assignee?, reporter?, labels?, " +
        "startDate?, dueDate?, sprint?, priority?, taskType?, created?, updated?, resolved?, links?, " +
        "comments?: [\"日時;作成者;本文\" | {body, at?, author?, internal?}], " +
        "attachments?: [\"日時;作成者;名前;URL\" | {url, name?, at?, author?, internal?}], " +
        "fields?: {名前かID: 値}, shareGroups?: [名前・親 › 子・ID], shareUsers?: [名前・メール・ID], inquiry?}], dryRun, " +
        "keyField?, jira?: {site, email?, token}, people?, newPeople?, jiraMarkup?, keepNumbers?}" +
        "（取り込んだ課題と同じ元のキーの行は、まだないコメント・添付だけを足す. 1 回にコメント 5000・添付 300 まで. " +
        "keepNumbers なら、元のキーが「<このプロジェクトのキー>-番号」の行をその番号で作る〈欠番は空ける. 番号が読めない・すでにある番号の行は作らない. 削除したタスクの番号は使える〉）"
    ),
    Endpoint(
      "POST",
      "/api/projects/{projectId}/import/embeds",
      "前に取り込んだタスクの説明・コメントの添付の印（「📎 名前」など）を、付いている添付の画像・リンクにする（管理者. " +
        "本体と添付を分けて取り込んだときの直し. 結果は {embedded, documents}）"
    ),
    Endpoint("PUT", "/api/comments/{commentId}", "自分のコメントを編集 {body}（プロジェクトの設定 commentEdit で許しているとき）"),
    Endpoint(
      "PUT",
      "/api/comments/{commentId}/internal",
      "コメントを窓口の\"ユーザ\"に見せない・見せる {internal}（ヘルプデスク。本文に貼った添付もそろえる。通知はしない）"
    ),
    Endpoint("DELETE", "/api/comments/{commentId}", "自分のコメントを削除（プロジェクトの設定 commentDelete で許しているとき。プロジェクトの管理者はほかの人のものも）"),
    Endpoint("GET", "/api/tasks/{taskId}/attachments", "添付ファイル"),
    Endpoint(
      "POST",
      "/api/tasks/{taskId}/attachments",
      "添付ファイルを追加（multipart/form-data の file）。ヘルプデスクの内部メモに貼るものは ?internal=true を付ける" +
        "（付けないと窓口の\"ユーザ\"に見え、内部メモに貼っても隠れない）"
    ),
    Endpoint(
      "PUT",
      "/api/attachments/{attachmentId}/internal",
      "添付ファイルを窓口の\"ユーザ\"に見せない・見せる {internal}（ヘルプデスク）"
    ),
    Endpoint("DELETE", "/api/attachments/{attachmentId}", "添付ファイルを削除"),
    Endpoint("GET", "/api/tasks/{taskId}/automations", "手動で実行できる自動化のルール"),
    Endpoint("POST", "/api/tasks/{taskId}/automations/{ruleId}/run", "自動化のルールを手動で実行"),
    Endpoint(
      "GET",
      "/api/search?q=&projectId=&limit=&offset=",
      "タスクの検索（絞り込み構文: project: status: assignee:me label: sprint:active due< is:open has: field:名前=値 order:-updated）"
    ),
    Endpoint("GET", "/api/filters", "保存した検索条件"),
    Endpoint("POST", "/api/filters", "検索条件を保存 {name, query}"),
    Endpoint("GET", "/api/notifications?kinds=mention&unread=true", "通知の一覧"),
    Endpoint("POST", "/api/notifications/read", "通知を既読にする {ids}"),
    Endpoint("POST", "/api/notifications/read-all", "通知をすべて既読にする"),
    Endpoint("GET", "/api/projects/{projectId}/webhooks", "Webhook（プロジェクト管理者）"),
    Endpoint("GET", "/api/projects/{projectId}/webhooks/sample?event={event}", "Webhook で送る JSON の見本"),
    Endpoint("POST", "/api/projects/{projectId}/webhooks", "Webhook を追加 {name, url, events, enabled}"),
    Endpoint("GET", "/api/projects/{projectId}/automations", "自動化のルール（プロジェクト管理者）"),
    Endpoint("POST", "/api/projects/{projectId}/automations", "自動化のルールを追加 {name, enabled, trigger, actions, runAs?}"),
    Endpoint("PUT", "/api/automations/{ruleId}", "自動化のルールを変える"),
    Endpoint("POST", "/api/automations/{ruleId}/run", "スケジュールのルールを今すぐ 1 回実行する"),
    Endpoint("POST", "/api/projects/{projectId}/automations/schedule-preview", "スケジュールの次の 10 回 {schedule, ruleId?}"),
    Endpoint("GET", "/api/projects/{projectId}/automation-runs", "自動化の実行結果"),
    Endpoint("GET", "/api/projects/{projectId}/repos", "連携しているリポジトリ"),
    Endpoint("POST", "/api/projects/{projectId}/repos", "リポジトリを追加 {provider, name, webUrl, apiUrl?, branch?, token?}"),
    Endpoint("POST", "/api/repos/{repoId}/poll", "リポジトリのコミット・プルリクエストを今すぐ取得"),
    Endpoint(
      "POST",
      "/api/repos/{repoId}/hook",
      "相手のサービス（GitHub・GitLab・Bitbucket・spiwakawaka）に Webhook を登録（同じ URL があれば上書き. 管理者）"
    ),
    Endpoint("GET", "/api/projects/{projectId}/scm", "全プロジェクト共通のリポジトリ連携の、このプロジェクトでの使い方（プロジェクト管理者）"),
    Endpoint(
      "PUT",
      "/api/projects/{projectId}/scm",
      "共通のリポジトリ連携の使い方を変える（プロジェクト管理者） {mode: on|off|selected, repos: [owner/repo]}"
    ),
    Endpoint("GET", "/api/admin/scm/alerts", "取得が止まっているリポジトリ連携（トークンの期限切れなど. 管理者）"),
    Endpoint("GET", "/api/admin/scm", "全プロジェクト共通のリポジトリ連携と、プロジェクトごとの使い方（管理者）"),
    Endpoint(
      "POST",
      "/api/admin/scm/repos",
      "共通のリポジトリ連携を追加（管理者. 変更・取得などは /api/repos/{repoId} と同じ） {provider, name, webUrl, apiUrl?, token?, allRepos?}"
    ),
    Endpoint("PUT", "/api/admin/scm/projects", "使い方をまとめて変える（管理者） [{projectId, usage: {mode, repos}}]"),
    Endpoint(
      "PUT",
      "/api/admin/scm/projects/{projectId}/keys",
      "共通のリポジトリ連携で、カスタムフィールドの値から探す移行元のキーを登録する（管理者. 置き換え） {keys: [NEW]}"
    ),
    Endpoint("POST", "/api/admin/scm/repos/{repoId}/share", "プロジェクトのリポジトリ連携を、全プロジェクト共通にする（管理者）"),
    Endpoint("POST", "/api/admin/scm/repos/{repoId}/unshare", "共通のリポジトリ連携を、プロジェクトの連携に戻す（管理者） {projectId}"),
    Endpoint("GET", "/api/admin/projects", "すべてのプロジェクトの名前と人数（管理者. 自分がメンバーでないものも. 中身は返さない）"),
    Endpoint("PATCH", "/api/admin/projects/{projectId}", "プロジェクトをアーカイブする・戻す（管理者） {archived}"),
    Endpoint(
      "GET",
      "/api/admin/projects/{projectId}/members",
      "メンバーの設定（管理者. members・groups の GET・PUT・DELETE は /api/projects/{projectId}/ と同じ形で、自分がメンバーでなくても使える）"
    ),
    Endpoint("GET", "/api/admin/users", "ユーザーの一覧（管理者）"),
    Endpoint("PATCH", "/api/admin/users/{userId}", "ユーザーを変える（管理者） {isAdmin?, disabled?}"),
    Endpoint("GET", "/api/admin/agents", "エージェント専用アカウントとキーの一覧（管理者・画面からのみ）"),
    Endpoint("POST", "/api/admin/agents", "エージェント専用アカウントを作る（管理者・画面からのみ） {name}"),
    Endpoint("PATCH", "/api/admin/agents/{agentId}", "エージェント専用アカウントの名前の変更・無効化（管理者・画面からのみ） {name?, disabled?}"),
    Endpoint(
      "POST",
      "/api/admin/agents/{agentId}/keys",
      "エージェント専用アカウントのキーを発行（管理者・画面からのみ。admin スコープは不可） {name, scopes, projectIds?, expiresInDays?}"
    ),
    Endpoint("DELETE", "/api/admin/agents/{agentId}/keys/{keyId}", "エージェント専用アカウントのキーを失効（管理者・画面からのみ）"),
    Endpoint("GET", "/api/admin/audit", "監査ログ（管理者）")
  )
}
