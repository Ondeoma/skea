package skea.integrations

import io.circe.{ACursor, Json}
import io.circe.parser.parse
import org.http4s.*
import sbirds.auth.Crypto

import java.time.{Instant, OffsetDateTime}

/**
 * 受信した Webhook の解析と署名の検証。
 * spiwakawaka は Forgejo（Gitea）と同じ形で送る（ヘッダー X-Forgejo-Event・X-Forgejo-Signature、本文は GitHub に近い形）。
 */
object ScmWebhook {

  private def header(h: Headers, name: String): Option[String] =
    h.get(org.typelevel.ci.CIString(name)).map(_.head.value)

  /** 署名を検証する。GitHub / spiwakawaka / Bitbucket は HMAC-SHA256、GitLab は秘密のトークンそのもの。 */
  def verify(p: ScmProvider, secret: String, headers: Headers, body: Array[Byte]): Boolean = {
    val expected = Crypto.hmacHex(secret, body)
    def sig(names: String*): Option[String] =
      names.toList.flatMap(header(headers, _)).headOption.map(_.trim.stripPrefix("sha256="))
    p match {
      case ScmProvider.GitLab => header(headers, "X-Gitlab-Token").exists(Crypto.constantTimeEquals(_, secret))
      case ScmProvider.GitHub => sig("X-Hub-Signature-256").exists(Crypto.constantTimeEquals(_, expected))
      case ScmProvider.Spiwakawaka =>
        sig("X-Forgejo-Signature", "X-Gitea-Signature", "X-Hub-Signature-256").exists(
          Crypto.constantTimeEquals(_, expected)
        )
      case ScmProvider.Bitbucket =>
        sig("X-Hub-Signature-256", "X-Hub-Signature").exists(Crypto.constantTimeEquals(_, expected))
    }
  }

  /**
   * イベントの名前（サービスのヘッダーそのまま）。
   * GitHub: push・pull_request・workflow_run・create・delete。spiwakawaka: push・pull_request・workflow_run・delete。
   * Bitbucket: repo:push・pullrequest:created など。GitLab: Push Hook・Merge Request Hook など。
   */
  def event(p: ScmProvider, headers: Headers): Option[String] = p match {
    case ScmProvider.GitHub => header(headers, "X-GitHub-Event")
    case ScmProvider.Spiwakawaka => header(headers, "X-Forgejo-Event") orElse header(headers, "X-Gitea-Event")
    case ScmProvider.Bitbucket => header(headers, "X-Event-Key")
    case ScmProvider.GitLab => header(headers, "X-Gitlab-Event")
  }

  /** push イベントか（それ以外は無視する。ping などは true を返さない）。 */
  def isPush(p: ScmProvider, headers: Headers): Boolean = event(p, headers).exists(e =>
    p match {
      case ScmProvider.GitLab => e == "Push Hook" || e == "Tag Push Hook"
      case ScmProvider.Bitbucket => e == "repo:push"
      case _ => e == "push"
    }
  )

  /** プルリクエスト（マージリクエスト）のイベントか。 */
  def isPull(p: ScmProvider, headers: Headers): Boolean = event(p, headers).exists(e =>
    p match {
      case ScmProvider.GitLab => e == "Merge Request Hook"
      case ScmProvider.Bitbucket => e.startsWith("pullrequest:") && !e.startsWith("pullrequest:comment")
      case _ => e == "pull_request"
    }
  )

  /** ブランチ・タグの作成・削除だけのイベントか（GitHub の create・delete、spiwakawaka の delete）。 */
  def isRefEvent(p: ScmProvider, headers: Headers): Boolean =
    (p == ScmProvider.GitHub || p == ScmProvider.Spiwakawaka) &&
      event(p, headers).exists(e => e == "create" || e == "delete")

  /** プルリクエスト（マージリクエスト）の本文。 */
  def pull(p: ScmProvider, body: String): Either[String, ScmPull] =
    parse(body).left.map(_ => "JSON として読めません").flatMap { j =>
      p match {
        case ScmProvider.Bitbucket =>
          val c = j.hcursor.downField("pullrequest")
          c.get[Int]("id").left.map(_ => "pullrequest.id がありません").map { n =>
            ScmPull(
              repoName(p, j),
              n,
              c.get[String]("title").getOrElse(""),
              c.get[String]("description").getOrElse(""),
              c.downField("links").downField("html").get[String]("href").getOrElse(""),
              c.get[String]("state").getOrElse("") match {
                case "MERGED" => "merged"
                case "OPEN" => "open"
                case _ => "closed" // DECLINED・SUPERSEDED
              },
              c.downField("source").downField("branch").get[String]("name").toOption,
              c.downField("source").downField("commit").get[String]("hash").toOption
            )
          }
        case ScmProvider.GitLab =>
          val c = j.hcursor.downField("object_attributes")
          c.get[Int]("iid").left.map(_ => "object_attributes.iid がありません").map { n =>
            ScmPull(
              repoName(p, j),
              n,
              c.get[String]("title").getOrElse(""),
              c.get[String]("description").getOrElse(""),
              c.get[String]("url").getOrElse(""),
              c.get[String]("state").getOrElse("") match {
                case "merged" => "merged"
                case "opened" => "open"
                case _ => "closed" // closed・locked
              },
              c.get[String]("source_branch").toOption,
              c.downField("last_commit").get[String]("id").toOption
            )
          }
        case _ =>
          val c = j.hcursor.downField("pull_request")
          c.get[Int]("number").left.map(_ => "pull_request.number がありません").map { n =>
            val merged = c.get[Boolean]("merged").getOrElse(false)
            ScmPull(
              repoName(p, j),
              n,
              c.get[String]("title").getOrElse(""),
              c.get[String]("body").getOrElse(""),
              c.get[String]("html_url").getOrElse(""),
              if merged then "merged" else if c.get[String]("state").contains("open") then "open" else "closed",
              c.downField("head").get[String]("ref").toOption,
              c.downField("head").get[String]("sha").toOption
            )
          }
      }
    }

  /** workflow_run の本文（終わったものだけ）。 */
  def run(p: ScmProvider, body: String): Either[String, Option[ScmRun]] =
    parse(body).left.map(_ => "JSON として読めません").map { j =>
      val c = j.hcursor.downField("workflow_run")
      for {
        sha <- c.get[String]("head_sha").toOption
        conclusion <- c.get[String]("conclusion").toOption.filter(_.nonEmpty)
      } yield ScmRun(
        repoName(p, j),
        sha,
        c.get[String]("name").orElse(c.get[String]("path")).getOrElse("ci"),
        conclusion,
        c.get[String]("html_url").getOrElse("")
      )
    }

  private def time(s: String): Instant =
    scala.util.Try(OffsetDateTime.parse(s).toInstant).orElse(scala.util.Try(Instant.parse(s))).getOrElse(Instant.now())

  private def branchOf(ref: Option[String]): Option[String] =
    ref.map(_.stripPrefix("refs/heads/")).filterNot(_.startsWith("refs/tags/"))

  /** push の本文のリポジトリ名（owner/repo）。 */
  def repoName(p: ScmProvider, j: Json): Option[String] = {
    val c = j.hcursor
    (p match {
      case ScmProvider.GitLab => c.downField("project").get[String]("path_with_namespace")
      case _ => c.downField("repository").get[String]("full_name")
    }).toOption.filter(_.nonEmpty)
  }

  /** リポジトリの画面の URL（ブランチの URL を作るため）。 */
  private def repoUrl(p: ScmProvider, c: ACursor): String =
    (p match {
      case ScmProvider.GitLab => c.downField("project").get[String]("web_url")
      case ScmProvider.Bitbucket => c.downField("repository").downField("links").downField("html").get[String]("href")
      case _ => c.downField("repository").get[String]("html_url")
    }).getOrElse("").stripSuffix("/")

  private def enc(s: String) = java.net.URLEncoder.encode(s, "UTF-8").replace("+", "%20").replace("%2F", "/")

  /** ブランチを開く画面の URL。 */
  private def branchUrl(p: ScmProvider, repo: String, name: String): String =
    if repo.isEmpty then ""
    else
      p match {
        case ScmProvider.GitLab => s"$repo/-/tree/${enc(name)}"
        case ScmProvider.Bitbucket => s"$repo/branch/${enc(name)}"
        case _ => s"$repo/tree/${enc(name)}"
      }

  private def zero(sha: Option[String]) = sha.exists(s => s.nonEmpty && s.forall(_ == '0'))

  /**
   * 本文からブランチを取り出す（タグは除く）。push のたびに、そのブランチを返す（結び付けは何度でもよい）。
   * 消されたものは deleted。event は [[event]] の値（GitHub の create・delete、spiwakawaka の delete を読む）。
   */
  def branches(p: ScmProvider, event: Option[String], body: String): Either[String, List[ScmBranch]] =
    parse(body).left.map(_ => "JSON として読めません").map { j =>
      val c = j.hcursor
      val repo = repoName(p, j)
      val web = repoUrl(p, c)
      def b(name: String, deleted: Boolean) = ScmBranch(repo, name, branchUrl(p, web, name), deleted)
      (p, event) match {
        // ブランチ・タグの作成・削除だけのイベント（ref は短い名前）
        case (ScmProvider.GitHub | ScmProvider.Spiwakawaka, Some(e @ ("create" | "delete"))) =>
          c.get[String]("ref").toOption.filter(_ => c.get[String]("ref_type").contains("branch"))
            .map(r => b(r.stripPrefix("refs/heads/"), e == "delete")).toList
        case (ScmProvider.Bitbucket, _) =>
          c.downField("push").downField("changes").as[List[Json]].getOrElse(Nil).flatMap { ch =>
            val cc = ch.hcursor
            def ref(side: String) =
              cc.downField(side).focus.filterNot(_.isNull).map(_.hcursor)
                .filter(_.get[String]("type").contains("branch")).flatMap(_.get[String]("name").toOption)
            ref("new").map(b(_, deleted = false)).orElse(ref("old").map(b(_, deleted = true))).toList
          }
        case _ =>
          // GitHub・spiwakawaka・GitLab の push（after が 0 ばかりなら消した）
          branchOf(c.get[String]("ref").toOption).filter(_.nonEmpty).map { name =>
            val deleted = c.get[Boolean]("deleted").getOrElse(false) || zero(c.get[String]("after").toOption)
            b(name, deleted)
          }.toList
      }
    }

  /** push の本文からコミットを取り出す。 */
  def commits(p: ScmProvider, body: String): Either[String, List[ScmCommit]] =
    parse(body).left.map(_ => "JSON として読めません").map { j =>
      val c = j.hcursor
      val repo = repoName(p, j)
      p match {
        case ScmProvider.Bitbucket =>
          c.downField("push").downField("changes").as[List[Json]].getOrElse(Nil).flatMap { ch =>
            val cc = ch.hcursor
            val branch = cc.downField("new").get[String]("name").toOption
            cc.downField("commits").as[List[Json]].getOrElse(Nil).map { cm =>
              val x = cm.hcursor
              ScmCommit(
                x.get[String]("hash").getOrElse(""),
                x.get[String]("message").getOrElse("").trim,
                x.downField("links").downField("html").get[String]("href").getOrElse(""),
                x.downField("author").downField(
                  "user"
                ).get[String]("display_name").orElse(x.downField("author").get[String]("raw")).getOrElse(""),
                time(x.get[String]("date").getOrElse("")),
                branch,
                repo
              )
            }
          }
        case _ =>
          val branch = branchOf(c.get[String]("ref").toOption)
          c.downField("commits").as[List[Json]].getOrElse(Nil).map { cm =>
            val x = cm.hcursor
            ScmCommit(
              x.get[String]("id").getOrElse(""),
              x.get[String]("message").getOrElse("").trim,
              x.get[String]("url").getOrElse(""),
              x.downField("author").get[String]("name").getOrElse(""),
              time(x.get[String]("timestamp").getOrElse("")),
              branch,
              repo
            )
          }
      }
    }.map(_.filter(_.sha.nonEmpty))
}
