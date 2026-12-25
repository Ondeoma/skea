package skea.api

import cats.effect.*
import cats.syntax.all.*
import io.circe.{ACursor, Json}
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.dsl.Http4sDsl
import org.http4s.headers.Authorization
import sbirds.mcp.{McpCaller, McpContent, McpServer, McpTool, McpUploads}
import sbirds.mcp.McpSchema.*
import skea.core.*
import skea.shared.*

/**
 * MCP（Model Context Protocol）のサーバー。POST /mcp に JSON-RPC を送る（Streamable HTTP。応答は JSON、SSE は使わない）。
 * 認証は APIキー（Bearer）か、sruru が MCP 用に出したアクセストークン（OAuth）。各ツールは REST API をそのキーで内部から呼ぶので、権限・スコープ・監査は REST API と同じになる。
 *
 * @param oauth Claude Code などに OAuth（sruru）で使わせるとき、リソースのメタデータと 401 の場所の知らせを出す.
 */
final class McpRoutes(api: HttpRoutes[IO],
                      sessions: SessionAuth,
                      publicUrl: String,
                      uploadKeys: McpUploads.Keys,
                      maxUploadBytes: Long,
                      oauth: Option[McpServer.OAuthResource] = None)
  extends Http4sDsl[IO] {

  // POST /mcp（JSON-RPC）と GET・DELETE /mcp（405）は sbirds.mcp.McpServer
  lazy val routes: HttpRoutes[IO] = McpServer.routes(host) <+> uploads.routes <+> HttpRoutes.of[IO] {
    case GET -> Root / "api" / "endpoints" => getEndpoints()
  }

  private def getEndpoints(): IO[Response[IO]] =
    Ok(ApiCatalog.all.map(e =>
      Json.obj("method" -> e.method.asJson, "path" -> e.path.asJson, "description" -> e.description.asJson)
    ))

  private val base = publicUrl.stripSuffix("/")

  private val headers = List("X-Skea-Mcp" -> "1")

  /** ファイルを上げる（base64 か、券で受ける口 PUT /mcp/uploads）. */
  private val uploads = new McpUploads(api, s"$base/mcp/uploads", uploadKeys, maxUploadBytes, headers)((_, j) =>
    s"添付しました: ${s(j, "fileName")}（${j.hcursor.get[Long]("size").getOrElse(0L)} バイト）\n" +
      s"本文に書くときの Markdown: ${McpUploads.markdown(s(j, "fileName"), s(j, "url"), s(j, "contentType"))}"
  )

  // ------------------------------------------------------------------ ツール

  private type Result = McpTool.Result
  private type Caller = McpCaller
  private type Tool = McpTool[Caller]
  private def Tool(name: String, description: String, schema: Json, readOnly: Boolean, destructive: Boolean = false)(
    run: (Caller, ACursor) => Result): Tool = McpTool(name, description, schema, readOnly, destructive)(run)
  private def path(segments: String*): Uri = McpCaller.path(segments*)

  private def opt(a: ACursor, k: String): Option[String] = a.get[String](k).toOption.map(_.trim)

  /** プロジェクトの設定一式（名前から ID を引くため）。 */
  private def meta(call: Caller, key: String): IO[Either[String, Json]] =
    call(Method.GET, path("api", "projects", "by-key", key.toUpperCase)).flatMap {
      case Left(e) => IO.pure(Left(e))
      case Right(p) => call(Method.GET, path("api", "projects", s(p, "id"), "meta"))
    }

  private def find(list: Json, k: String, name: String): Option[String] =
    list.asArray.toList.flatten.find(x => s(x, k) == name || s(x, "id") == name).map(x => s(x, "id"))

  /** 窓口（ヘルプデスク）のプロジェクトの ID をキーで引く（参加している窓口だけ）。 */
  private def helpProjectId(call: Caller, key: String): IO[Either[String, String]] =
    call(Method.GET, path("api", "help", "projects")).map(_.flatMap(j =>
      j.asArray.toList.flatten.find(p => s(p, "key").equalsIgnoreCase(key.trim)).map(p => s(p, "projectId"))
        .toRight(s"窓口「$key」が見つかりません（list_help_projects を参照）")
    ))

  /** 共有先の名前（「全社 › 営業部」か、いちばん下の「営業部」）を ID にする。 */
  private def shareIds(list: Json, idKey: String, names: List[String], what: String): Either[String, List[String]] =
    names.traverse { n =>
      val xs = list.asArray.toList.flatten
      xs.find(x => s(x, "name") == n.trim).orElse(xs.find(x => s(x, "name").split(" › ").last == n.trim))
        .map(x => s(x, idKey)).toRight(s"共有できる${what}に「$n」がありません（get_help_form を参照）")
    }

  /** 代理の起票の依頼者（ID かメール）を REST API の本文の項目にする。名前は同じ名前の別人がいるので受け付けない。 */
  private def requesterId(call: Caller, v: String): IO[Either[String, (String, Json)]] =
    IO.pure(
      if uuidOpt(v).isDefined then Right("onBehalfOf" -> v.asJson)
      else if v.contains("@") then Right("onBehalfOfEmail" -> v.asJson)
      else Left(s"依頼者「$v」はメールか ID で指定してください")
    )

  /** 窓口のすべてのグループ（名前は「親 › 子」）と、グループに入っている人（代理の起票で共有先の名前を引くため）。 */
  private def allShareTargets(call: Caller, pid: String): IO[Either[String, (Json, Json)]] =
    call(Method.GET, path("api", "projects", pid, "helpdesk")).map(_.flatMap(j =>
      j.hcursor.get[List[RequesterGroupDto]]("groups").left.map(_.getMessage).map(gs =>
        (
          Json.fromValues(gs.map(g =>
            Json.obj("groupId" -> g.id.asJson, "name" -> RequesterGroups.path(gs, g).asJson)
          )),
          Json.fromValues(gs.flatMap(_.members).distinctBy(_.id).map(u =>
            Json.obj("userId" -> u.id.asJson, "name" -> u.name.asJson)
          ))
        )
      )
    ))

  /** 窓口のフォーム（入力するカスタムフィールド）と、共有できるグループ・人。 */
  private def helpForm(call: Caller, pid: String): IO[Either[String, (Json, Json, Json)]] =
    (
      call(Method.GET, path("api", "help", "projects", pid, "form")),
      call(Method.GET, path("api", "help", "projects", pid, "share-options")),
      call(Method.GET, path("api", "help", "projects", pid, "share-user-options"))
    ).mapN((f, g, u) => (f, g, u).tupled)

  /** ユーザーの指定（me・名前・メール・ID）を ID にする。 */
  private def userId(call: Caller, v: String): IO[Either[String, Option[String]]] =
    v.trim match {
      case "" | "none" | "なし" => IO.pure(Right(None))
      case "me" | "自分" => call(Method.GET, path("api", "me")).map(_.map(j => Some(s(j, "id"))))
      case x if uuidOpt(x).isDefined => IO.pure(Right(Some(x)))
      case x => call(Method.GET, path("api", "users").withQueryParam("q", x)).map(_.flatMap(j =>
          j.asArray.toList.flatten.headOption.map(u => Some(s(u, "id"))).toRight(s"ユーザー「$x」が見つかりません")
        ))
    }

  /** create_task / update_task の引数を REST API の本文にする。 */
  private def taskBody(call: Caller, m: Json, a: ACursor): IO[Either[String, Json]] = {
    val c = m.hcursor
    def opt2(k: String) = a.downField(k).focus.filterNot(_.isNull).map(_.asString.getOrElse("")).map(_.trim)
    (for {
      status <- opt2("status").traverse(n =>
        IO.pure(find(c.downField("statuses").focus.getOrElse(Json.Null), "name", n).toRight(s"ステータス「$n」がありません"))
      )
      sprint <- opt2("sprint").traverse { n =>
        val ss = c.downField("sprints").focus.getOrElse(Json.Null)
        IO.pure(n match {
          case "backlog" | "none" | "バックログ" => Right(Json.Null)
          case "active" => ss.asArray.toList.flatten.find(x => s(x, "state") == "active").map(x =>
              s(x, "id").asJson
            ).toRight("進行中のスプリントがありません")
          case x => find(ss, "name", x).map(_.asJson).toRight(s"スプリント「$x」がありません")
        })
      }
      assignee <- opt2("assignee").traverse(v => userId(call, v))
      labels <- IO.pure(a.get[List[String]]("labels").toOption.traverse(ls =>
        ls.traverse(n =>
          find(
            c.downField("labels").focus.getOrElse(Json.Null),
            "name",
            n
          ).toRight(s"ラベル「$n」がありません（先に call_api でラベルを作ってください）")
        )
      ))
      parent <- opt2("parentKey").filter(_.nonEmpty).traverse(k =>
        call(Method.GET, path("api", "tasks", k)).map(_.map(j => s(j.hcursor.downField("task").focus.get, "id")))
      )
      fields <- IO.pure(a.downField("fields").as[Map[String, Json]].toOption.traverse(fs =>
        fs.toList.traverse((n, v) =>
          find(c.downField("fields").focus.getOrElse(Json.Null), "name", n).toRight(s"フィールド「$n」がありません").map(_ -> v)
        ).map(Json.fromFields)
      ))
    } yield (status.sequence, sprint.sequence, assignee.sequence, labels, parent.sequence, fields).mapN {
      (st, sp, as, lb, pa, fs) =>
        Json.fromFields(List(
          opt(a, "title").map("title" -> _.asJson),
          // 説明はエディタの文書（JSON）で持つので、Markdown を文書にする（文字列のままだと画面に出ない）
          opt(a, "description").map(d => "description" -> RichText.fromMarkdown(d)),
          st.map("statusId" -> _.asJson),
          sp.map("sprintId" -> _),
          as.map(x => "assigneeId" -> x.asJson),
          lb.map("labelIds" -> _.asJson),
          pa.map("parentId" -> _.asJson),
          opt2("dueDate").map(d => "dueDate" -> (if d.isEmpty then Json.Null else d.asJson)),
          opt2("startDate").map(d => "startDate" -> (if d.isEmpty then Json.Null else d.asJson)),
          opt2("priority").map(p => "priority" -> p.asJson),
          opt2("type").map(t => "taskType" -> t.asJson),
          fs.map("fields" -> _)
        ).flatten)
    })
  }

  private val taskProps = List(
    "title" -> str("タイトル"),
    "description" -> str("説明（Markdown）"),
    "status" -> str("ステータス名"),
    "assignee" -> str("担当者（me・名前・メール・ID。空文字で外す）"),
    "labels" -> strs("ラベル名の配列（置き換え）"),
    "sprint" -> str("スプリント名・active・backlog"),
    "dueDate" -> str("期日 yyyy-MM-dd（空文字で外す）"),
    "startDate" -> str("開始日 yyyy-MM-dd"),
    "priority" -> str("優先度 highest / high / medium / low / lowest"),
    "type" -> str(s"種類 ${TaskType.all.map(t => s"$t（${TaskType.label(t)}）").mkString(" / ")}"),
    "parentKey" -> str("親タスクのID（SKEA-1）"),
    "fields" -> obj("カスタムフィールド {フィールド名: 値}")
  )

  private val tools: List[Tool] = List(
    Tool("get_me", "自分（この APIキーの持ち主）の情報とキーのスコープ。", schema(Nil), readOnly = true)((call, _) =>
      call(Method.GET, path("api", "me")).asText
    ),
    Tool("list_projects", "見られるプロジェクトの一覧（キー・名前・自分の権限）。", schema(Nil), readOnly = true) {
      (call, _) =>
        call(Method.GET, path("api", "projects")).map(_.map(j =>
          j.asArray.toList.flatten.map(p =>
            s"- ${s(p, "key")}: ${s(p, "name")}（${s(p, "role")}） id=${s(p, "id")}"
          ).mkString("\n")
        ))
    },
    Tool(
      "get_project",
      "プロジェクトの設定（ステータス・ラベル・スプリント・カスタムフィールド・メンバー）。",
      schema(List("projectKey"), "projectKey" -> str("プロジェクトのキー")),
      readOnly = true
    )((call, a) => need(a, "projectKey").withArgs(k => meta(call, k).asText)),
    Tool(
      "search_tasks",
      "タスクを検索する。query は全文検索の語と絞り込み構文（project:SKEA status:進行中 assignee:me label:バグ sprint:active due<2026-12-01 is:open is:overdue is:inquiry（ヘルプデスクの問い合わせ）・is:agent（エージェントが作ったタスク） has:attachment field:名前=値 order:-updated）。",
      schema(List("query"), "query" -> str("検索の条件"), "limit" -> int("件数（既定50）")),
      readOnly = true
    ) {
      (call, a) =>
        need(a, "query").withArgs(q =>
          call(
            Method.GET,
            path("api", "search").withQueryParam("q", q).withQueryParam("limit", a.get[Int]("limit").getOrElse(50))
          ).map(_.flatMap { j =>
            j.hcursor.get[String]("error").toOption match {
              case Some(e) => Left(e)
              case None =>
                val hits = j.hcursor.downField("hits").as[List[Json]].getOrElse(Nil)
                Right((s"${j.hcursor.get[Int]("total").getOrElse(0)} 件" :: hits.map { h =>
                  {
                    val t = h.hcursor.downField("task")
                    s"- ${t.get[String]("key").getOrElse("")} ${t.get[String]("title").getOrElse("")}（期日 ${t.get[String]("dueDate").getOrElse("なし")}、担当 ${t.downField("assignee").get[String]("name").getOrElse("なし")}）${
                        if h.hcursor.get[Boolean]("fuzzy").getOrElse(false) then "［あいまい一致］" else ""
                      } $base/tasks/${t.get[String]("key").getOrElse("")}"
                  }
                }).mkString("\n"))
            }
          })
        )
    },
    Tool(
      "get_task",
      "タスクの詳細（説明・サブタスク・リンク・カスタムフィールド・コメント・作業時間・リンクしたコミット・プルリクエスト・ブランチ・添付）。説明とコメントは Markdown。" +
        "添付や本文の画像（/api/attachments/… の URL）の中身は get_attachment で読む。",
      schema(List("key"), "key" -> str("タスクID（SKEA-12）")),
      readOnly = true
    ) {
      (call, a) =>
        need(a, "key").withArgs(k =>
          call(Method.GET, path("api", "tasks", k)).flatMap {
            case Left(e) => IO.pure(Left(e))
            case Right(d) =>
              val id = d.hcursor.downField("task").get[String]("id").getOrElse(k)
              (
                call(Method.GET, path("api", "tasks", id, "comments")),
                call(Method.GET, path("api", "tasks", id, "worklogs")),
                call(Method.GET, path("api", "tasks", id, "attachments"))
              ).tupled.map {
                (cs, ws, as) =>
                  Right(Json.obj(
                    "task" -> d.hcursor.downField("task").focus.getOrElse(Json.Null),
                    "description" -> RichText.toMarkdown(
                      d.hcursor.downField("description").focus.filterNot(_.isNull).getOrElse(RichText.empty)
                    ).asJson,
                    "subtasks" -> d.hcursor.downField("subtasks").focus.getOrElse(Json.Null),
                    "links" -> d.hcursor.downField("links").focus.getOrElse(Json.Null),
                    "predecessors" -> d.hcursor.downField("predecessors").focus.getOrElse(Json.Null),
                    "fields" -> d.hcursor.downField("fields").focus.getOrElse(Json.Null),
                    "commits" -> d.hcursor.downField("commits").focus.getOrElse(Json.Null),
                    "pulls" -> d.hcursor.downField("pulls").focus.getOrElse(Json.Null),
                    "branches" -> d.hcursor.downField("branches").focus.getOrElse(Json.Null),
                    "comments" -> cs.toOption.flatMap(_.asArray).toList.flatten.map(c =>
                      Json.obj(
                        "id" -> c.hcursor.get[String]("id").getOrElse("").asJson,
                        "author" -> c.hcursor.downField("author").get[String]("name").getOrElse("").asJson,
                        "at" -> c.hcursor.get[String]("createdAt").getOrElse("").asJson,
                        "text" ->
                          RichText.toMarkdown(c.hcursor.downField("body").focus.getOrElse(RichText.empty)).asJson
                      )
                    ).asJson,
                    "worklogs" -> ws.getOrElse(Json.arr()),
                    "attachments" -> as.toOption.flatMap(_.asArray).toList.flatten.map(f =>
                      Json.obj(
                        "id" -> s(f, "id").asJson,
                        "fileName" -> s(f, "fileName").asJson,
                        "contentType" -> s(f, "contentType").asJson,
                        "size" -> f.hcursor.get[Long]("size").getOrElse(0L).asJson
                      )
                    ).asJson,
                    "url" -> s"$base/tasks/$k".asJson
                  ).spaces2)
              }
          }
        )
    },
    Tool(
      "create_task",
      "タスクを作る。",
      schema(List("projectKey", "title"), (("projectKey" -> str("プロジェクトのキー")) :: taskProps)*),
      readOnly = false
    ) {
      (call, a) =>
        need(a, "projectKey").withArgs(k =>
          meta(call, k).flatMap {
            case Left(e) => IO.pure(Left(e))
            case Right(m) => taskBody(call, m, a).flatMap {
                case Left(e) => IO.pure(Left(e))
                case Right(b) => call(
                    Method.POST,
                    path("api", "projects", m.hcursor.downField("project").get[String]("id").getOrElse(""), "tasks"),
                    Some(b)
                  )
                    .map(_.map(t => s"${s(t, "key")} を作りました: $base/tasks/${s(t, "key")}"))
              }
          }
        )
    },
    Tool(
      "update_task",
      "タスクを変える（指定したものだけ）。",
      schema(List("key"), (("key" -> str("タスクID")) :: taskProps)*),
      readOnly = false
    ) {
      (call, a) =>
        need(a, "key").withArgs(k =>
          call(Method.GET, path("api", "tasks", k)).flatMap {
            case Left(e) => IO.pure(Left(e))
            case Right(d) =>
              val pid = d.hcursor.downField("task").get[String]("projectId").getOrElse("")
              val tid = d.hcursor.downField("task").get[String]("id").getOrElse("")
              call(Method.GET, path("api", "projects", pid, "meta")).flatMap {
                case Left(e) => IO.pure(Left(e))
                case Right(m) => taskBody(call, m, a).flatMap {
                    case Left(e) => IO.pure(Left(e))
                    case Right(b) =>
                      call(Method.PATCH, path("api", "tasks", tid), Some(b)).map(_.map(_ => s"$k を更新しました"))
                  }
              }
          }
        )
    },
    Tool(
      "move_task",
      "タスクを別のプロジェクトへ移す（サブタスクも。タスクIDは新しくなり、前のIDでも引ける。移す先に無いフィールドの値は外れる。" +
        "ふつうのプロジェクトから窓口へ移すと、それまでのコメント・添付はすべて内部になる）。",
      schema(
        List("key", "projectKey"),
        "key" -> str("タスクID"),
        "projectKey" -> str("移す先のプロジェクトのキー"),
        "status" -> str("移した後のステータス名（省くと同じ名前か同じ区分のもの）")
      ),
      readOnly = false
    ) {
      (call, a) =>
        (need(a, "key"), need(a, "projectKey")).tupled.withArgs((k, pk) =>
          meta(call, pk).flatMap {
            case Left(e) => IO.pure(Left(e))
            case Right(m) =>
              val status = opt(a, "status").traverse(n =>
                find(m.hcursor.downField("statuses").focus.getOrElse(Json.Null), "name", n)
                  .toRight(s"ステータス「$n」がありません")
              )
              status match {
                case Left(e) => IO.pure(Left(e))
                case Right(st) =>
                  val pid = m.hcursor.downField("project").get[String]("id").getOrElse("")
                  val b = Json.obj("projectId" -> pid.asJson, "statusId" -> st.asJson).dropNullValues
                  call(Method.POST, path("api", "tasks", k, "transfer"), Some(b))
                    .map(_.map(t => s"$k を移しました。新しいIDは ${s(t, "key")} です: $base/tasks/${s(t, "key")}"))
              }
          }
        )
    },
    Tool(
      "delete_task",
      "タスクを削除する（サブタスクも）。",
      schema(List("key"), "key" -> str("タスクID")),
      readOnly = false,
      destructive = true
    ) {
      (call, a) =>
        need(a, "key").withArgs(k =>
          call(Method.GET, path("api", "tasks", k)).flatMap {
            case Left(e) => IO.pure(Left(e))
            case Right(d) => call(
                Method.DELETE,
                path("api", "tasks", d.hcursor.downField("task").get[String]("id").getOrElse(""))
              ).map(_.map(_ => s"$k を削除しました"))
          }
        )
    },
    Tool(
      "add_comment",
      "タスクにコメントする（Markdown。@メンションは使えない）。",
      schema(List("key", "text"), "key" -> str("タスクID"), "text" -> str("本文（Markdown）")),
      readOnly = false
    ) {
      (call, a) =>
        (need(a, "key"), need(a, "text")).tupled.withArgs((k, t) =>
          call(Method.POST, path("api", "tasks", k, "comments"), Some(Json.obj("body" -> t.asJson))).map(_.map(c =>
            s"コメントしました: $base/tasks/$k#comment-${s(c, "id")}"
          ))
        )
    },
    Tool(
      "add_attachment",
      "タスクにファイルを添付する（画面の画像・PDF など）。" + McpUploads.Help +
        "添付したファイルをコメントや説明で見せるときは、返ってきた Markdown（画像は ![名前](URL)）を本文に書く。" +
        "ヘルプデスクの内部メモに貼るファイルは、必ず internal=true で添付する（付けずに添付すると窓口の\"ユーザ\"に見え、内部メモに貼っても隠れない）。",
      schema(
        List("key", "name"),
        (("key" -> str("タスクID")) :: McpUploads.props :::
          List("internal" -> bool(
            "ヘルプデスクの内部メモに貼るものは true（窓口の\"ユーザ\"には見せない。公開のコメントに貼ると公開になる）。省略すると公開"
          )))*
      ),
      readOnly = false
    ) {
      (call, a) =>
        need(a, "key").withArgs { k =>
          val internal = a.get[Boolean]("internal").contains(true)
          val uri = path("api", "tasks", k, "attachments").withQueryParam("internal", internal.toString)
          uploads.run(call, a, McpUploads.Target(uri))
        }
    },
    McpTool.contents[Caller](
      "get_attachment",
      "添付ファイルの中身を読む（タスク・問い合わせの添付や、説明・コメントに貼った画像）。画像は見られる形で、文字のファイルは本文で、" +
        "PDF などはファイルとして返す。大きな画像は縮める。id には添付の ID か、本文の URL（/api/attachments/…・/api/help/attachments/…）を渡す。",
      schema(List("id"), "id" -> str("添付の ID か、本文に書かれた URL"))
    ) {
      (call, a) =>
        need(a, "id").flatMap(v => McpContent.uuidIn(v).map((v, _)).toRight("添付の ID か URL を指定してください")) match {
          case Left(e) => IO.pure(Left(e))
          case Right((v, id)) =>
            // 窓口の"ユーザ"は窓口の添付の URL で読む（エージェントの URL で読めなければ、窓口の URL でも試す）
            val (agent, help) = (path("api", "attachments", id), path("api", "help", "attachments", id))
            val (first, second) = if v.contains("/help/") then (help, agent) else (agent, help)
            call.download(first).flatMap {
              case Left(e) if e.startsWith("403") || e.startsWith("404") => call.download(second)
              case r => IO.pure(r)
            }.map(_.map(f => McpContent.file(f, s"$base${first.renderString}")))
        }
    },
    Tool(
      "log_work",
      "作業時間を記録する。",
      schema(
        List("key", "time"),
        "key" -> str("タスクID"),
        "time" -> str("時間（1h30m、90m、1.5h）"),
        "date" -> str("作業日 yyyy-MM-dd（既定は今日）"),
        "note" -> str("メモ")
      ),
      readOnly = false
    ) {
      (call, a) =>
        (need(a, "key"), need(a, "time").flatMap(t => Minutes.parse(t).toRight(s"時間として読めません: $t"))).tupled.withArgs(
          (k, m) =>
            call(
              Method.POST,
              path("api", "tasks", k, "worklogs"),
              Some(Json.obj(
                // 省くと、サーバーが利用者のタイムゾーンでの今日にする
                "workDate" -> opt(a, "date").getOrElse("").asJson,
                "minutes" -> m.asJson,
                "note" -> opt(a, "note").asJson
              ))
            ).map(_.map(_ => s"$k に ${Minutes.format(m)} を記録しました"))
        )
    },
    Tool(
      "list_worklogs",
      "作業時間の一覧（誰がいつ何に何時間）。",
      schema(
        Nil,
        "from" -> str("開始日 yyyy-MM-dd（既定は今週の月曜）"),
        "to" -> str("終了日"),
        "projectKey" -> str("プロジェクトで絞る"),
        "user" -> str("ユーザーで絞る（me・名前）")
      ),
      readOnly = true
    ) {
      (call, a) =>
        val pidF = opt(a, "projectKey").filter(_.nonEmpty).traverse(k =>
          call(Method.GET, path("api", "projects", "by-key", k.toUpperCase)).map(_.map(p => s(p, "id")))
        )
        (
          pidF.map(_.sequence),
          opt(a, "user").filter(_.nonEmpty).traverse(userId(call, _)).map(_.sequence.map(_.flatten))
        ).tupled.flatMap {
          case (Left(e), _) => IO.pure(Left(e))
          case (_, Left(e)) => IO.pure(Left(e))
          case (Right(pid), Right(uid)) =>
            val q = List("from" -> opt(a, "from"), "to" -> opt(a, "to"), "projectId" -> pid, "userId" -> uid).collect {
              case (k, Some(v)) if v.nonEmpty => k -> v
            }
            call(
              Method.GET,
              q.foldLeft(path("api", "worklogs"))((u, kv) => u.withQueryParam(kv._1, kv._2))
            ).map(_.map(j =>
              j.asArray.toList.flatten.map(w =>
                s"${s(w, "workDate")} ${w.hcursor.downField("user").get[String]("name").getOrElse("")} ${s(w, "taskKey")} ${s(w, "taskTitle")} ${Minutes.format(w.hcursor.get[Int]("minutes").getOrElse(0))} ${s(w, "note")}"
              ).mkString("\n")
            ))
        }
    },
    Tool(
      "get_board",
      "カンバン（アクティブなスプリントのタスクをステータスごとに）。",
      schema(List("projectKey"), "projectKey" -> str("プロジェクトのキー")),
      readOnly = true
    ) {
      (call, a) =>
        need(a, "projectKey").withArgs(k =>
          meta(call, k).flatMap {
            case Left(e) => IO.pure(Left(e))
            case Right(m) =>
              val pid = m.hcursor.downField("project").get[String]("id").getOrElse("")
              call(Method.GET, path("api", "projects", pid, "board")).map(_.map { b =>
                val ts = b.hcursor.downField("tasks").as[List[Json]].getOrElse(Nil)
                val sprint = b.hcursor.downField("sprint").get[String]("name").getOrElse("（進行中のスプリントなし）")
                (s"スプリント: $sprint" :: m.hcursor.downField("statuses").as[List[Json]].getOrElse(Nil).map { st =>
                  val items = ts.filter(t => s(t, "statusId") == s(st, "id")).map(t =>
                    s"  - ${s(t, "key")} ${s(t, "title")}（${t.hcursor.downField("assignee").get[String]("name").getOrElse("未割り当て")}）"
                  )
                  (s"## ${s(st, "name")}（${items.size}）" :: items).mkString("\n")
                }).mkString("\n")
              })
          }
        )
    },
    Tool(
      "list_notifications",
      "自分への通知（未読・メンションで絞れる）。",
      schema(
        Nil,
        "kinds" -> str("種類（mention,assigned,comment,updated,status,due,automation のカンマ区切り）"),
        "unreadOnly" -> Json.obj("type" -> "boolean".asJson)
      ),
      readOnly = true
    ) {
      (call, a) =>
        val u =
          List("kinds" -> opt(a, "kinds"), "unread" -> a.get[Boolean]("unreadOnly").toOption.map(_.toString)).collect {
            case (k, Some(v)) => k -> v
          }
            .foldLeft(path("api", "notifications"))((u, kv) => u.withQueryParam(kv._1, kv._2))
        call(Method.GET, u).asText
    },
    Tool(
      "list_help_projects",
      "参加している窓口（ヘルプデスクのプロジェクト）の一覧。問い合わせは create_help_request で、ユーザ（問い合わせ）の立場で作る。",
      schema(Nil),
      readOnly = true
    ) {
      (call, _) =>
        call(Method.GET, path("api", "help", "projects")).map(_.map(j =>
          j.asArray.toList.flatten.map(p =>
            s"- ${s(p, "key")}: ${s(p, "name")}（${p.hcursor.get[String]("role").getOrElse("未参加")}） ${s(p, "description")}"
          ).mkString("\n")
        ))
    },
    Tool(
      "get_help_form",
      "窓口の新しい問い合わせのフォーム（入力するカスタムフィールドと必須か・選択肢、入力できる標準の項目（priority・dueDate））と、共有できるグループ・人。",
      schema(List("projectKey"), "projectKey" -> str("窓口のキー")),
      readOnly = true
    ) {
      (call, a) =>
        need(a, "projectKey").withArgs(k =>
          helpProjectId(call, k).flatMap {
            case Left(e) => IO.pure(Left(e))
            case Right(pid) =>
              (helpForm(call, pid), call(Method.GET, path("api", "help", "projects", pid, "form-layout"))).mapN(
                (form, layout) => (form, layout).tupled
              ).map(_.map { case ((f, g, u), l) =>
                val keys = l.asArray.toList.flatten.flatMap(_.asString)
                Json.obj(
                  "standard" -> Json.fromValues(
                    (Option.when(keys.contains("priority"))("priority") ++
                      Option.when(keys.contains("due"))("dueDate")).map(_.asJson)
                  ),
                  "fields" -> Json.fromValues(f.asArray.toList.flatten.map(x =>
                    Json.obj(
                      "name" -> s(x, "name").asJson,
                      "kind" -> s(x, "kind").asJson,
                      "required" -> x.hcursor.get[Boolean]("required").getOrElse(false).asJson,
                      "options" -> x.hcursor.downField("options").focus.getOrElse(Json.arr()),
                      "hint" -> x.hcursor.get[String]("helpHint").getOrElse("").asJson
                    )
                  )),
                  "groups" -> Json.fromValues(g.asArray.toList.flatten.map(x => s(x, "name").asJson)),
                  "users" -> Json.fromValues(u.asArray.toList.flatten.map(x => s(x, "name").asJson))
                ).spaces2
              })
          }
        )
    },
    Tool(
      "create_help_request",
      "窓口に新しい問い合わせを作る（このキーの持ち主が、ユーザ（問い合わせ）として起票する。担当者は窓口のリーダーになる）。" +
        "fields はフォームのカスタムフィールドを名前で指定し、groups・users は作成と同時に共有する先（get_help_form を参照）。" +
        "requester を指定すると、その人の代理で起票する（エージェント専用アカウントだけ。起票者・共有の範囲はその人のものになる）。",
      schema(
        List("projectKey", "title"),
        "projectKey" -> str("窓口のキー"),
        "title" -> str("件名"),
        "description" -> str("内容（Markdown）"),
        "fields" -> obj("カスタムフィールド {名前: 値}"),
        "groups" -> strs("共有するグループの名前"),
        "users" -> strs("共有する人の名前（同じグループの人）"),
        "requester" -> str("代理で起票するときの依頼者（メールか ID）"),
        "priority" -> str(s"優先度（${Priority.all.mkString(" / ")}。窓口のフォームに出しているときだけ。get_help_form の standard を参照）"),
        "dueDate" -> str("希望の期日（YYYY-MM-DD。窓口のフォームに出しているときだけ）")
      ),
      readOnly = false
    ) {
      (call, a) =>
        (need(a, "projectKey"), need(a, "title")).tupled.withArgs((k, title) =>
          (
            helpProjectId(call, k),
            opt(a, "requester").filter(_.nonEmpty).traverse(v => requesterId(call, v))
          ).tupled.flatMap {
            case (Left(e), _) => IO.pure(Left(e))
            case (_, Some(Left(e))) => IO.pure(Left(e))
            case (Right(pid), behalf) => helpForm(call, pid).flatMap {
                case Left(e) => IO.pure(Left(e))
                case Right((form, mine, mineU)) =>
                  // 代理の起票では、共有の候補は依頼者のもの。名前は窓口のすべてのグループ・人から引き、共有できるかは REST API が確かめる
                  behalf.fold(IO.pure(Right((mine, mineU)): Either[String, (Json, Json)]))(_ =>
                    allShareTargets(call, pid)
                  ).flatMap {
                    case Left(e) => IO.pure(Left(e))
                    case Right((gs, us)) =>
                      val names = (k: String) => a.get[List[String]](k).toOption.getOrElse(Nil)
                      (
                        shareIds(gs, "groupId", names("groups"), "グループ"),
                        shareIds(us, "userId", names("users"), "人"),
                        a.downField("fields").as[Map[String, Json]].toOption.getOrElse(Map.empty).toList.traverse(
                          (n, v) =>
                            find(form, "name", n).toRight(s"窓口のフォームにフィールド「$n」がありません（get_help_form を参照）")
                              .map(_ -> v)
                        )
                      ).tupled match {
                        case Left(e) => IO.pure(Left(e))
                        case Right((g, u, fs)) =>
                          val body = Json.fromFields(List(
                            Some("title" -> title.asJson),
                            opt(a, "description").filter(_.nonEmpty).map("description" -> _.asJson),
                            Option(g).filter(_.nonEmpty).map("groupIds" -> _.asJson),
                            Option(u).filter(_.nonEmpty).map("userIds" -> _.asJson),
                            Option(fs).filter(_.nonEmpty).map(x => "fields" -> Json.fromFields(x)),
                            opt(a, "priority").filter(_.nonEmpty).map("priority" -> _.asJson),
                            opt(a, "dueDate").filter(_.nonEmpty).map("dueDate" -> _.asJson),
                            behalf.flatMap(_.toOption)
                          ).flatten)
                          call(Method.POST, path("api", "help", "projects", pid, "tasks"), Some(body)).map(_.map(t =>
                            s"${s(t, "key")} で受け付けました: $base/help/t/${s(t, "key")}"
                          ))
                      }
                  }
              }
          }
        )
    },
    Tool(
      "list_api_endpoints",
      "REST API の一覧。専用のツールがない操作（スプリントの開始・設定の変更など）は call_api で行える。",
      schema(Nil),
      readOnly = true
    ) {
      (_, _) =>
        IO.pure(Right(ApiCatalog.all.map(e => s"${e.method} ${e.path} — ${e.description}").mkString("\n")))
    },
    Tool(
      "call_api",
      "任意の REST API を呼ぶ（画面でできることはすべてできる。list_api_endpoints を参照）。権限はこのキーの持ち主と同じ。",
      schema(
        List("method", "path"),
        "method" -> str("GET / POST / PUT / PATCH / DELETE"),
        "path" -> str("/api/ で始まるパス（クエリを含めてよい）"),
        "body" -> obj("JSON の本文")
      ),
      readOnly = false
    ) {
      (call, a) =>
        (need(a, "method").map(_.toUpperCase), need(a, "path")).tupled.withArgs {
          (m, p) =>
            (
              Method.fromString(m).toOption.filter(x => Set("GET", "POST", "PUT", "PATCH", "DELETE")(x.name)),
              Uri.fromString(p).toOption.filter(_.path.renderString.startsWith("/api/"))
            ) match {
              case (Some(method), Some(uri)) => call(method, uri, a.downField("body").focus.filterNot(_.isNull)).asText
              case (None, _) => IO.pure(Left("method は GET / POST / PUT / PATCH / DELETE です"))
              case _ => IO.pure(Left("path は /api/ で始めてください"))
            }
        }
    }
  )

  // ------------------------------------------------------------------ MCP の枠（sbirds.mcp.McpServer）に差し込む、skea の部分

  private lazy val host = new McpServer.Host[AuthSession, Caller] {
    val settings = McpServer.Settings(
      "skea",
      toolFailed = ErrorCode.McpToolFailed,
      maxBatch = 50,
      batchTooLarge = n => s"バッチは${n}件までです",
      readOnlyDenied = "参照専用の APIキーでは変更できません",
      hideDenied = false,
      oauth = oauth,
      // add_attachment が base64 でファイル（10MB まで）を受け取るので、本文の上限を広げる
      maxBodyBytes = Some(McpCaller.MaxBodyBytesWithFiles)
    )
    val tools = McpRoutes.this.tools
    def session(req: Request[IO], auth: Authorization) =
      sessions.fromRequest(Request[IO](Method.GET, Uri.unsafeFromString("/mcp")).putHeaders(auth))
    def unauthorized =
      sbirds.http.Errors.respond(sbirds.shared.AppError(
        ErrorCode.NotLoggedIn,
        Some("APIキー（Authorization: Bearer）が必要です")
      ))
    def context(req: Request[IO], auth: Authorization, s: AuthSession) =
      new McpCaller(api, auth, headers)
    def canWrite(s: AuthSession) = s.canWrite
    def instructions(s: AuthSession) =
      "skea（チームのタスク管理）のプロジェクト・タスク・スプリント・コメント・作業時間を読み書きするツールです。" +
        "タスクは search_tasks（絞り込み構文が使える）で探し、get_task で詳細を読みます。タスクIDは SKEA-12 の形です。" +
        "添付や本文の画像の中身は get_attachment で読みます（URL をそのまま開いても、ログインが要るので読めません）。" +
        "窓口（ヘルプデスク）への問い合わせは、list_help_projects で窓口を探し、create_help_request で作ります。" +
        "専用のツールがない操作は list_api_endpoints で REST API を調べ、call_api で行えます。権限はこの APIキーの持ち主と同じです。"
  }
}
