package skea.integrations

import cats.effect.*
import io.circe.{ACursor, Json}
import org.http4s.*
import org.http4s.circe.CirceEntityDecoder.*
import org.http4s.client.Client
import org.http4s.headers.Authorization

import java.time.{Instant, OffsetDateTime}

/** 各サービスの REST API で、最近のコミット（Webhook を設定できない環境向けのポーリング）と、過去の分（コミット・プルリクエスト・ブランチ）を読む。 */
final class ScmApi(http: Client[IO]) {

  /** Webhook の登録（ScmHooks）. */
  val hooks: ScmHooks = new ScmHooks(http, this)

  /** API の URL（未指定ならサービスの既定。spiwakawaka は Web の URL の origin。そこに /api/repos/… が付く）。 */
  def apiBase(p: ScmProvider, webUrl: String, apiUrl: Option[String]): String =
    apiUrl.map(_.stripSuffix("/")).getOrElse(p match {
      case ScmProvider.GitHub => "https://api.github.com"
      case ScmProvider.GitLab =>
        val u = Uri.unsafeFromString(webUrl)
        s"${u.scheme.fold("https")(_.value)}://${u.authority.fold("gitlab.com")(_.toString)}/api/v4"
      case ScmProvider.Bitbucket => "https://api.bitbucket.org/2.0"
      case ScmProvider.Spiwakawaka =>
        val u = Uri.unsafeFromString(webUrl)
        s"${u.scheme.fold("https")(_.value)}://${u.authority.fold("")(_.toString)}"
    })

  private def get(url: String, auth: Header.ToRaw): IO[Json] =
    http.expect[Json](Request[IO](
      Method.GET,
      Uri.unsafeFromString(url)
    ).putHeaders(auth, "Accept" -> "application/json", "User-Agent" -> "skea"))

  private def s(c: ACursor, k: String) = c.get[String](k).getOrElse("")

  private def githubCommit(j: Json, branch: Option[String]): ScmCommit = {
    val c = j.hcursor
    ScmCommit(
      s(c, "sha"),
      c.downField("commit").get[String]("message").getOrElse("").trim,
      s(c, "html_url"),
      c.downField("commit").downField("author").get[String]("name").getOrElse(""),
      scala.util.Try(
        Instant.parse(c.downField("commit").downField("author").get[String]("date").getOrElse(""))
      ).getOrElse(Instant.now()),
      branch
    )
  }

  private def gitlabCommit(j: Json, branch: Option[String]): ScmCommit = {
    val c = j.hcursor
    ScmCommit(
      s(c, "id"),
      s(c, "message").trim,
      s(c, "web_url"),
      s(c, "author_name"),
      scala.util.Try(OffsetDateTime.parse(s(c, "committed_date")).toInstant).getOrElse(Instant.now()),
      branch
    )
  }

  private def bitbucketCommit(j: Json, branch: Option[String]): ScmCommit = {
    val c = j.hcursor
    ScmCommit(
      s(c, "hash"),
      s(c, "message").trim,
      c.downField("links").downField("html").get[String]("href").getOrElse(""),
      c.downField("author").get[String]("raw").getOrElse(""),
      scala.util.Try(OffsetDateTime.parse(s(c, "date")).toInstant).getOrElse(Instant.now()),
      branch
    )
  }

  private def spiwakawakaCommit(j: Json, base: String, name: String, branch: Option[String]): ScmCommit = {
    val c = j.hcursor
    ScmCommit(
      s(c, "sha"),
      s(c, "message").trim,
      s"$base/$name/commit/${s(c, "sha")}",
      c.downField("author").get[String]("name").getOrElse(""),
      scala.util.Try(Instant.parse(c.downField("author").get[String]("at").getOrElse(""))).getOrElse(Instant.now()),
      branch
    )
  }

  /** name は owner/repo（Bitbucket は workspace/repo、GitLab はグループを含むパス）。 */
  def recentCommits(p: ScmProvider,
                    webUrl: String,
                    apiUrl: Option[String],
                    name: String,
                    branch: Option[String],
                    token: String): IO[List[ScmCommit]] = {
    val base = apiBase(p, webUrl, apiUrl)
    val a = auth(p, token)
    p match {
      case ScmProvider.Spiwakawaka =>
        // spiwakawaka の API（/api/repos/{名前空間}/{名前}/commits. 応答は CommitDto の並び）. 画面の URL は origin/{owner/repo}/commit/{sha}
        val q = branch.fold("")(b => s"&ref=${enc(b)}")
        get(
          s"$base/api/repos/$name/commits?limit=50$q",
          a
        ).map(_.asArray.toList.flatten.map(spiwakawakaCommit(_, base, name, branch)))
      case ScmProvider.GitHub =>
        val q = branch.fold("")(b => s"&sha=${enc(b)}")
        get(s"$base/repos/$name/commits?per_page=50$q", a).map(_.asArray.toList.flatten.map(githubCommit(_, branch)))
      case ScmProvider.GitLab =>
        val q = branch.fold("")(b => s"&ref_name=${enc(b)}")
        get(s"$base/projects/${enc(name)}/repository/commits?per_page=50$q", a)
          .map(_.asArray.toList.flatten.map(gitlabCommit(_, branch)))
      case ScmProvider.Bitbucket =>
        val path = branch.fold(s"$base/repositories/$name/commits")(b => s"$base/repositories/$name/commits/${enc(b)}")
        get(
          s"$path?pagelen=50",
          a
        ).map(_.hcursor.downField("values").as[List[Json]].getOrElse(Nil).map(bitbucketCommit(_, branch)))
    }
  }

  /** 最近更新されたリポジトリ（owner/repo）。owner を指定するとその組織・ユーザー・グループのものだけ（一括監視のポーリング）。 */
  def recentRepos(p: ScmProvider,
                  webUrl: String,
                  apiUrl: Option[String],
                  owner: Option[String],
                  token: String,
                  limit: Int = 20): IO[List[String]] = {
    val base = apiBase(p, webUrl, apiUrl)
    val a = auth(p, token)
    val names: IO[List[String]] = p match {
      case ScmProvider.GitHub =>
        get(
          owner.fold(s"$base/user/repos?sort=pushed&per_page=$limit")(o =>
            s"$base/orgs/${enc(o)}/repos?sort=pushed&per_page=$limit"
          ),
          a
        )
          .handleErrorWith(e =>
            owner.fold(IO.raiseError(e))(o => get(s"$base/users/${enc(o)}/repos?sort=pushed&per_page=$limit", a))
          )
          .map(_.asArray.toList.flatten.flatMap(_.hcursor.get[String]("full_name").toOption))
      case ScmProvider.Spiwakawaka =>
        get(s"$base/api/repos?limit=$limit" + owner.fold("")(o => s"&namespace=${enc(o)}"), a)
          .map(_.asArray.toList.flatten.flatMap(_.hcursor.get[String]("fullName").toOption))
      case ScmProvider.GitLab =>
        val q =
          owner.fold(s"$base/projects?membership=true")(o => s"$base/groups/${enc(o)}/projects?include_subgroups=true")
        get(s"$q&order_by=last_activity_at&per_page=$limit", a)
          .map(_.asArray.toList.flatten.flatMap(_.hcursor.get[String]("path_with_namespace").toOption))
      case ScmProvider.Bitbucket =>
        get(
          owner.fold(s"$base/repositories?role=member&sort=-updated_on&pagelen=$limit")(o =>
            s"$base/repositories/${enc(o)}?sort=-updated_on&pagelen=$limit"
          ),
          a
        )
          .map(_.hcursor.downField(
            "values"
          ).as[List[Json]].getOrElse(Nil).flatMap(_.hcursor.get[String]("full_name").toOption))
    }
    names.map(_.take(limit))
  }

  // ---------------------------------------------------------------- 過去の分（ページを送って読む）

  /** 認証の見出し. Bitbucket で「メールアドレス:トークン」なら Atlassian の API トークン（Basic 認証）、GitLab は PRIVATE-TOKEN、ほかは Bearer. */
  def auth(p: ScmProvider, token: String): Header.ToRaw = p match {
    case ScmProvider.GitLab => ("PRIVATE-TOKEN" -> token)
    case ScmProvider.Bitbucket if token.contains(':') =>
      val (user, pass) = token.splitAt(token.indexOf(':'))
      Authorization(BasicCredentials(user, pass.drop(1)))
    case _ => Authorization(Credentials.Token(AuthScheme.Bearer, token))
  }

  private val enc = java.net.URLEncoder.encode(_: String, "UTF-8")

  /** 1 ページずつ読む. next が次のページ（無ければ終わり）. keep が false になった要素が出たら、そこで終える（古いものまで来た）. */
  private def pages[A](first: String, max: Int, auth: Header.ToRaw)(read: Json => (List[A], Option[String]))(
    keep: A => Boolean): IO[List[A]] = {
    def go(url: String, acc: Vector[A]): IO[Vector[A]] =
      get(url, auth).flatMap { j =>
        val (items, next) = read(j)
        val kept = items.takeWhile(keep)
        val all = acc ++ kept
        if all.size >= max || kept.size < items.size then IO.pure(all.take(max))
        else next.fold(IO.pure(all))(go(_, all))
      }
    go(first, Vector.empty).map(_.toList)
  }

  /** ページ番号で送る API（GitHub・GitLab）: 件数が per に満たなければ終わり. */
  private def numberedPages[A](url: String, per: Int, max: Int, auth: Header.ToRaw)(item: Json => Option[A])(
    keep: A => Boolean): IO[List[A]] = {
    def go(page: Int, acc: Vector[A]): IO[Vector[A]] =
      get(url + s"&page=$page", auth).flatMap { j =>
        val items = j.asArray.toList.flatten.flatMap(item)
        val kept = items.takeWhile(keep)
        val all = acc ++ kept
        if all.size >= max || kept.size < items.size || j.asArray.forall(_.size < per) then IO.pure(all.take(max))
        else go(page + 1, all)
      }
    go(1, Vector.empty).map(_.toList)
  }

  /** Bitbucket の一覧（values と next）. */
  private def bb(j: Json): (List[Json], Option[String]) =
    (j.hcursor.downField("values").as[List[Json]].getOrElse(Nil), j.hcursor.get[String]("next").toOption)

  /** すべてのリポジトリ（owner/repo）. owner を指定するとその組織・ユーザー・グループ・ワークスペースのものだけ. max まで. */
  def allRepos(p: ScmProvider,
               webUrl: String,
               apiUrl: Option[String],
               owner: Option[String],
               token: String,
               max: Int = 500): IO[List[String]] = {
    val base = apiBase(p, webUrl, apiUrl)
    val a = auth(p, token)
    def full(j: Json, k: String) = j.hcursor.get[String](k).toOption
    p match {
      case ScmProvider.GitHub =>
        val url = owner.fold(s"$base/user/repos?sort=pushed&per_page=100")(o =>
          s"$base/orgs/${enc(o)}/repos?sort=pushed&per_page=100"
        )
        numberedPages(url, 100, max, a)(full(_, "full_name"))(_ => true).handleErrorWith(e =>
          owner.fold(IO.raiseError(e))(o =>
            numberedPages(s"$base/users/${enc(o)}/repos?sort=pushed&per_page=100", 100, max, a)(full(_, "full_name"))(
              _ => true
            )
          )
        )
      case ScmProvider.GitLab =>
        val url =
          owner.fold(s"$base/projects?membership=true")(o => s"$base/groups/${enc(o)}/projects?include_subgroups=true")
        numberedPages(url + "&order_by=last_activity_at&per_page=100", 100, max, a)(full(_, "path_with_namespace"))(_ =>
          true
        )
      case ScmProvider.Bitbucket =>
        val url = owner.fold(s"$base/repositories?role=member&sort=-updated_on&pagelen=100")(o =>
          s"$base/repositories/${enc(o)}?sort=-updated_on&pagelen=100"
        )
        pages(url, max, a) { j =>
          val (vs, n) = bb(j); (vs.flatMap(full(_, "full_name")), n)
        }(_ => true)
      case ScmProvider.Spiwakawaka =>
        get(s"$base/api/repos?limit=$max" + owner.fold("")(o => s"&namespace=${enc(o)}"), a)
          .map(_.asArray.toList.flatten.flatMap(full(_, "fullName")).take(max))
    }
  }

  private def instant(v: String): Option[Instant] =
    scala.util.Try(Instant.parse(v)).orElse(scala.util.Try(OffsetDateTime.parse(v).toInstant)).toOption

  /** since 以降のコミット（新しい順. 既定のブランチか branch. Bitbucket はすべてのブランチ）. max まで. */
  def commitsSince(p: ScmProvider,
                   webUrl: String,
                   apiUrl: Option[String],
                   name: String,
                   branch: Option[String],
                   token: String,
                   since: Option[Instant],
                   max: Int = 5000): IO[List[ScmCommit]] = {
    val base = apiBase(p, webUrl, apiUrl)
    val a = auth(p, token)
    val keep = (c: ScmCommit) => since.forall(s => !c.at.isBefore(s))
    p match {
      case ScmProvider.GitHub =>
        val q = branch.fold("")(b => s"&sha=${enc(b)}") + since.fold("")(s => s"&since=${enc(s.toString)}")
        numberedPages(
          s"$base/repos/$name/commits?per_page=100$q",
          100,
          max,
          a
        )(j => Some(githubCommit(j, branch)))(keep)
      case ScmProvider.GitLab =>
        val q = branch.fold("")(b => s"&ref_name=${enc(b)}") + since.fold("")(s => s"&since=${enc(s.toString)}")
        numberedPages(s"$base/projects/${enc(name)}/repository/commits?per_page=100$q", 100, max, a)(j =>
          Some(gitlabCommit(j, branch))
        )(keep)
      case ScmProvider.Bitbucket =>
        val path = branch.fold(s"$base/repositories/$name/commits")(b => s"$base/repositories/$name/commits/${enc(b)}")
        pages(s"$path?pagelen=100", max, a) { j =>
          val (vs, n) = bb(j); (vs.map(bitbucketCommit(_, branch)), n)
        }(keep)
      case ScmProvider.Spiwakawaka =>
        val q = branch.fold("")(b => s"&ref=${enc(b)}")
        def go(skip: Int, acc: Vector[ScmCommit]): IO[Vector[ScmCommit]] =
          get(s"$base/api/repos/$name/commits?limit=200&skip=$skip$q", a).flatMap { j =>
            val items = j.asArray.toList.flatten.map(spiwakawakaCommit(_, base, name, branch))
            val kept = items.takeWhile(keep)
            val all = acc ++ kept
            if all.size >= max || kept.size < items.size || items.size < 200 then IO.pure(all.take(max))
            else go(skip + 200, all)
          }
        go(0, Vector.empty).map(_.toList)
    }
  }

  /** since 以降に更新されたプルリクエスト（すべての状態. 新しく更新された順）. max まで. */
  def pullsSince(p: ScmProvider,
                 webUrl: String,
                 apiUrl: Option[String],
                 name: String,
                 token: String,
                 since: Option[Instant],
                 max: Int = 2000): IO[List[ScmPull]] = {
    val base = apiBase(p, webUrl, apiUrl)
    val a = auth(p, token)
    def at(j: Json, k: String) = j.hcursor.get[String](k).toOption.flatMap(instant)
    val keep = (x: (ScmPull, Option[Instant])) => since.forall(s => x._2.forall(!_.isBefore(s)))
    val pulls: IO[List[(ScmPull, Option[Instant])]] = p match {
      case ScmProvider.GitHub =>
        numberedPages(s"$base/repos/$name/pulls?state=all&sort=updated&direction=desc&per_page=100", 100, max, a) { j =>
          val c = j.hcursor
          c.get[Int]("number").toOption.map(n =>
            ScmPull(
              Some(name),
              n,
              s(c, "title"),
              c.get[String]("body").getOrElse(""),
              s(c, "html_url"),
              if c.get[String]("merged_at").toOption.exists(_.nonEmpty) then "merged"
              else if s(c, "state") == "open" then "open"
              else "closed",
              c.downField("head").get[String]("ref").toOption,
              c.downField("head").get[String]("sha").toOption
            ) -> at(j, "updated_at")
          )
        }(keep)
      case ScmProvider.GitLab =>
        val q = since.fold("")(s => s"&updated_after=${enc(s.toString)}")
        numberedPages(
          s"$base/projects/${enc(name)}/merge_requests?state=all&order_by=updated_at&per_page=100$q",
          100,
          max,
          a
        ) { j =>
          val c = j.hcursor
          c.get[Int]("iid").toOption.map(n =>
            ScmPull(
              Some(name),
              n,
              s(c, "title"),
              c.get[String]("description").getOrElse(""),
              s(c, "web_url"),
              s(c, "state") match { case "opened" => "open"; case "merged" => "merged"; case _ => "closed" },
              c.get[String]("source_branch").toOption,
              c.get[String]("sha").toOption
            ) -> at(j, "updated_at")
          )
        }(keep)
      case ScmProvider.Bitbucket =>
        val states = List("OPEN", "MERGED", "DECLINED", "SUPERSEDED").map(x => s"state=$x").mkString("&")
        pages(s"$base/repositories/$name/pullrequests?$states&sort=-updated_on&pagelen=50", max, a) { j =>
          val (vs, n) = bb(j)
          (
            vs.flatMap { v =>
              val c = v.hcursor
              c.get[Int]("id").toOption.map(id =>
                ScmPull(
                  Some(name),
                  id,
                  s(c, "title"),
                  c.get[String]("description").getOrElse(""),
                  c.downField("links").downField("html").get[String]("href").getOrElse(""),
                  s(c, "state") match { case "OPEN" => "open"; case "MERGED" => "merged"; case _ => "closed" },
                  c.downField("source").downField("branch").get[String]("name").toOption,
                  c.downField("source").downField("commit").get[String]("hash").toOption
                ) -> at(v, "updated_on")
              )
            },
            n
          )
        }(keep)
      case ScmProvider.Spiwakawaka =>
        get(s"$base/api/repos/$name/pulls?limit=500", a).map(_.asArray.toList.flatten.flatMap { j =>
          val c = j.hcursor
          c.get[Int]("number").toOption.map(n =>
            ScmPull(
              Some(name),
              n,
              s(c, "title"),
              c.get[String]("body").getOrElse(""),
              s"$base/$name/pulls/$n",
              s(c, "state") match { case "open" => "open"; case "merged" => "merged"; case _ => "closed" },
              c.get[String]("sourceBranch").toOption,
              c.get[String]("headSha").toOption
            ) -> at(j, "updatedAt")
          )
        }.filter(keep).take(max))
    }
    pulls.map(_.map(_._1))
  }

  /** いまあるブランチ（max まで）. url はブランチを開く画面. */
  def branches(p: ScmProvider,
               webUrl: String,
               apiUrl: Option[String],
               name: String,
               token: String,
               max: Int = 1000): IO[List[ScmBranch]] = {
    val base = apiBase(p, webUrl, apiUrl)
    val a = auth(p, token)
    val repoUrl = p match {
      case ScmProvider.Spiwakawaka => s"$base/$name"
      case _ => s"${webUrl.stripSuffix("/")}/$name"
    }
    def branch(n: String) = ScmBranch(Some(name), n, ScmWebhook.branchUrl(p, repoUrl, n), deleted = false)
    def named(j: Json) = j.hcursor.get[String]("name").toOption.map(branch)
    p match {
      case ScmProvider.GitHub =>
        numberedPages(s"$base/repos/$name/branches?per_page=100", 100, max, a)(named)(_ => true)
      case ScmProvider.GitLab =>
        numberedPages(s"$base/projects/${enc(name)}/repository/branches?per_page=100", 100, max, a)(named)(_ => true)
      case ScmProvider.Bitbucket =>
        pages(s"$base/repositories/$name/refs/branches?pagelen=100", max, a) { j =>
          val (vs, n) = bb(j); (vs.flatMap(named), n)
        }(_ => true)
      case ScmProvider.Spiwakawaka =>
        get(s"$base/api/repos/$name/branches", a).map(_.asArray.toList.flatten.flatMap(named).take(max))
    }
  }
}
