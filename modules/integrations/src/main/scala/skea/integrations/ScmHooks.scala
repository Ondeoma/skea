package skea.integrations

import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.*
import org.http4s.client.Client

/** Webhook を登録した結果. created・updated は作った・上書きした数, failed は登録できなかった先とわけ. */
final case class ScmHookResult(created: Int, updated: Int, failed: List[String]) {
  def ++(o: ScmHookResult): ScmHookResult = ScmHookResult(created + o.created, updated + o.updated, failed ++ o.failed)
}

object ScmHookResult {
  val empty: ScmHookResult = ScmHookResult(0, 0, Nil)
}

/** 相手の API が断った（status は HTTP の状態. detail は応答の頭）. */
final case class ScmHookError(status: Int, detail: String) extends Exception(s"HTTP $status: $detail")

/**
 * リポジトリ（または組織・グループ・ワークスペース）に、skea の Webhook を API で登録する.
 * 同じ URL の Webhook が既にあれば、作らずに上書きする（何度押しても 1 つ. 秘密の値を作り直したときも、これで合わせる）.
 * - GitHub: リポジトリ（/repos/{owner/repo}/hooks）・組織（/orgs/{org}/hooks）
 * - GitLab: プロジェクト（/projects/{path}/hooks）・グループ（/groups/{path}/hooks. Premium）
 * - Bitbucket: リポジトリ（/repositories/{ws/repo}/hooks）・ワークスペース（/workspaces/{ws}/hooks. 画面では作れない）
 * - spiwakawaka: リポジトリ（/api/repos/{ns/name}/hooks）. まとめての Webhook は無いので、一括監視では配下のリポジトリごとに登録する.
 */
final class ScmHooks(client: Client[IO], api: ScmApi) {

  private val http = ScmApi.bounded(client)

  /** spiwakawaka の一括監視で、登録するリポジトリの上限. */
  val MaxRepos = 200

  /**
   * 登録する. name は 1 つのリポジトリなら owner/repo（GitLab はグループを含むパス）、一括監視なら組織・グループ・ワークスペースの名前.
   * 一括監視で名前が空なら、登録する先が決まらないので断る（Left）.
   */
  def register(p: ScmProvider,
               webUrl: String,
               apiUrl: Option[String],
               name: String,
               allRepos: Boolean,
               hookUrl: String,
               secret: String,
               token: String): IO[Either[String, ScmHookResult]] = {
    val base = api.apiBase(p, webUrl, apiUrl)
    val a = api.auth(p, token)
    val n = name.trim.stripPrefix("/").stripSuffix("/")
    if allRepos && n.isEmpty && p != ScmProvider.Spiwakawaka then
      IO.pure(Left(ScmHooks.ownerRequired(p)))
    else if !allRepos && n.isEmpty then IO.pure(Left("リポジトリの名前を入れてください"))
    else if allRepos && p == ScmProvider.Spiwakawaka then
      api.allRepos(p, webUrl, apiUrl, Option(n).filter(_.nonEmpty), token, MaxRepos).attempt.flatMap {
        case Left(e) => IO.pure(Left(ScmHooks.explain(p, e)))
        case Right(repos) =>
          repos.foldLeftM(ScmHookResult.empty)((acc, r) =>
            one(p, a, ScmHooks.target(p, base, r, allRepos = false), hookUrl, secret).map(acc ++ _)
          ).map(Right(_))
      }
    else {
      val t = ScmHooks.target(p, base, n, allRepos)
      one(p, a, t, hookUrl, secret).map(r => if r.failed.nonEmpty then Left(r.failed.mkString("\n")) else Right(r))
    }
  }

  /** 1 か所に登録する（一覧を見て、同じ URL があれば上書き、無ければ作る）. 失敗は failed に入れる. */
  private def one(p: ScmProvider,
                  a: Header.ToRaw,
                  t: ScmHooks.Target,
                  hookUrl: String,
                  secret: String): IO[ScmHookResult] = {
    val body = ScmHooks.body(p, hookUrl, secret)
    call(Method.GET, t.list, a, None).flatMap { j =>
      ScmHooks.items(p, j).find(h => ScmHooks.urlOf(p, h).contains(hookUrl)).flatMap(ScmHooks.idOf) match {
        case Some(id) => call(ScmHooks.updateMethod(p), t.item(id), a, Some(body)).as(ScmHookResult(0, 1, Nil))
        case None => call(Method.POST, t.create, a, Some(body)).as(ScmHookResult(1, 0, Nil))
      }
    }.handleError(e => ScmHookResult(0, 0, List(s"${t.label}: ${ScmHooks.explain(p, e)}")))
  }

  private def call(m: Method, url: String, a: Header.ToRaw, body: Option[Json]): IO[Json] = {
    val req = Request[IO](m, Uri.unsafeFromString(url))
      .putHeaders(a, "Accept" -> "application/json", "User-Agent" -> "skea")
    http.run(body.fold(req)(b => req.withEntity(b))).use { res =>
      res.bodyText.compile.string.flatMap { t =>
        if res.status.isSuccess then IO.pure(io.circe.parser.parse(t).getOrElse(Json.Null))
        else IO.raiseError(ScmHookError(res.status.code, t.take(300)))
      }
    }
  }
}

object ScmHooks {

  /** 登録する先. list は一覧、create は作る、item は 1 つ（上書き）の URL. label は失敗の表示に使う名前. */
  final case class Target(label: String, list: String, create: String, item: String => String)

  private def enc(s: String) = java.net.URLEncoder.encode(s, "UTF-8").replace("+", "%20")

  /** GitHub・spiwakawaka・Bitbucket の名前（owner/repo）は / を残す. GitLab はパスを 1 つの値にする（/ も符号にする）. */
  private def path(s: String) = s.split('/').map(enc).mkString("/")

  def target(p: ScmProvider, base: String, name: String, allRepos: Boolean): Target = {
    def t(label: String, root: String, listQ: String = "") =
      Target(label, s"$root$listQ", root, id => s"$root/${enc(id)}")
    p match {
      case ScmProvider.GitHub =>
        if allRepos then t(s"組織 $name", s"$base/orgs/${enc(name)}/hooks", "?per_page=100")
        else t(name, s"$base/repos/${path(name)}/hooks", "?per_page=100")
      case ScmProvider.GitLab =>
        if allRepos then t(s"グループ $name", s"$base/groups/${enc(name)}/hooks", "?per_page=100")
        else t(name, s"$base/projects/${enc(name)}/hooks", "?per_page=100")
      case ScmProvider.Bitbucket =>
        if allRepos then t(s"ワークスペース $name", s"$base/workspaces/${enc(name)}/hooks", "?pagelen=100")
        else t(name, s"$base/repositories/${path(name)}/hooks", "?pagelen=100")
      case ScmProvider.Spiwakawaka => t(name, s"$base/api/repos/${path(name)}/hooks")
    }
  }

  /** 受け取るイベント（skea の受け口 ScmWebhook が読むもの）. */
  val GitHubEvents: List[String] = List("push", "pull_request", "create", "delete", "workflow_run")
  val BitbucketEvents: List[String] =
    List("repo:push", "pullrequest:created", "pullrequest:updated", "pullrequest:fulfilled", "pullrequest:rejected")
  val SpiwakawakaEvents: List[String] = List("push", "pull_request", "ci")

  def body(p: ScmProvider, url: String, secret: String): Json = p match {
    case ScmProvider.GitHub =>
      Json.obj(
        "name" -> "web".asJson,
        "active" -> true.asJson,
        "events" -> GitHubEvents.asJson,
        "config" -> Json.obj(
          "url" -> url.asJson,
          "content_type" -> "json".asJson,
          "secret" -> secret.asJson,
          "insecure_ssl" -> "0".asJson
        )
      )
    case ScmProvider.GitLab =>
      Json.obj(
        "url" -> url.asJson,
        "token" -> secret.asJson,
        "push_events" -> true.asJson,
        "merge_requests_events" -> true.asJson,
        "enable_ssl_verification" -> true.asJson
      )
    case ScmProvider.Bitbucket =>
      Json.obj(
        "description" -> "skea".asJson,
        "url" -> url.asJson,
        "active" -> true.asJson,
        "secret" -> secret.asJson,
        "events" -> BitbucketEvents.asJson
      )
    case ScmProvider.Spiwakawaka =>
      Json.obj(
        "kind" -> "webhook".asJson,
        "url" -> url.asJson,
        "secret" -> secret.asJson,
        "events" -> SpiwakawakaEvents.asJson,
        "active" -> true.asJson
      )
  }

  def updateMethod(p: ScmProvider): Method = p match {
    case ScmProvider.GitHub => Method.PATCH
    case _ => Method.PUT
  }

  /** 一覧の要素（Bitbucket は values の中）. */
  def items(p: ScmProvider, j: Json): List[Json] = p match {
    case ScmProvider.Bitbucket => j.hcursor.downField("values").as[List[Json]].getOrElse(Nil)
    case _ => j.asArray.toList.flatten
  }

  def urlOf(p: ScmProvider, h: Json): Option[String] = p match {
    case ScmProvider.GitHub => h.hcursor.downField("config").get[String]("url").toOption
    case _ => h.hcursor.get[String]("url").toOption
  }

  /** Webhook の ID（GitHub・GitLab は数、Bitbucket は {uuid}、spiwakawaka は UUID）. */
  def idOf(h: Json): Option[String] =
    h.hcursor.downField("uuid").as[String].toOption
      .orElse(h.hcursor.downField("id").focus.flatMap(v => v.asString.orElse(v.asNumber.map(_.toString))))

  def ownerRequired(p: ScmProvider): String = p match {
    case ScmProvider.GitHub => "一括監視で登録するには、組織（Organization）の名前を入れてください"
    case ScmProvider.GitLab => "一括監視で登録するには、グループの名前（パス）を入れてください"
    case _ => "一括監視で登録するには、ワークスペースの名前を入れてください"
  }

  /** 要る権限の案内（403 のとき）. */
  def permissionHint(p: ScmProvider): String = p match {
    case ScmProvider.GitHub =>
      "トークンに admin:repo_hook（組織なら admin:org_hook）の権限か、fine-grained なら Webhooks（組織なら Organization webhooks）の書き込みの権限と、リポジトリ・組織の管理者の権限が要ります"
    case ScmProvider.GitLab =>
      "トークンに api のスコープと、プロジェクトの Maintainer（グループなら Owner）の権限が要ります。グループの Webhook は Premium 以上です"
    case ScmProvider.Bitbucket =>
      "トークンに read:webhook:bitbucket・write:webhook:bitbucket のスコープと、リポジトリ・ワークスペースの管理者の権限が要ります"
    case ScmProvider.Spiwakawaka => "トークンに、そのリポジトリの管理者の権限が要ります"
  }

  /** 失敗のわけ（状態ごとに、確かめることを添える）. */
  def explain(p: ScmProvider, e: Throwable): String = e match {
    case ScmHookError(401, _) =>
      "認証できませんでした（トークンの種類・期限" + (if p == ScmProvider.Bitbucket then "・メールアドレス" else "") + "を確かめてください）"
    case ScmHookError(403, _) => s"権限がありません（${permissionHint(p)}）"
    case ScmHookError(404, _) => "見つかりません（名前・URL と、トークンでその先を見られるかを確かめてください）"
    case ScmHookError(s, d) => s"HTTP $s: ${d.linesIterator.nextOption().getOrElse("").take(200)}"
    case other => ScmApi.failure(other)
  }
}
