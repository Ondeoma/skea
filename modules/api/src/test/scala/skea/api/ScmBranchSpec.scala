package skea.api

import cats.effect.IO
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import sbirds.auth.Crypto
import skea.shared.*

import java.util.UUID

/** リポジトリの Webhook: Bitbucket・GitLab のプルリクエストと、ブランチ名のタスクIDでのブランチのリンク。DB を使う（ApiDbSuite）。 */
class ScmBranchSpec extends ApiDbSuite {

  /** プロジェクト・タスク・リポジトリを作り、(管理者のトークン, タスク, Webhook を送る関数) を返す。 */
  private def setup(env: Env, provider: String) = {
    val pkey = "B" + UUID.randomUUID().toString.filter(_.isLetter).toUpperCase.take(6)
    for {
      a <- env.user("連携 二郎")
      (adm, at) = a
      _ <- env.users.update(adm.id, Some(true), None)
      p <- env.post(at, "/api/projects", CreateProjectReq(pkey, "連携", None).asJson)
      pid = p._2.hcursor.get[UUID]("id").toOption.get
      t <- env.post(at, s"/api/projects/$pid/tasks", CreateTaskReq("ログイン").asJson).map(_._2.as[TaskDto].toOption.get)
      r <- env.post(
        at,
        s"/api/projects/$pid/repos",
        RepoReq(provider, "team/app", "https://git.example.com/team/app", None, None, None, None).asJson
      )
      repoId = r._2.hcursor.get[UUID]("id").toOption.get
      secret = r._2.hcursor.get[String]("secret").toOption.get
    } yield {
      def hook(event: String, body: Json): IO[(Status, Json)] = {
        val bytes = body.noSpaces.getBytes("UTF-8")
        val sig = Crypto.hmacHex(secret, bytes)
        val hs: List[Header.ToRaw] = provider match {
          case "github" => List("X-GitHub-Event" -> event, "X-Hub-Signature-256" -> s"sha256=$sig")
          case "bitbucket" => List("X-Event-Key" -> event, "X-Hub-Signature" -> s"sha256=$sig")
          case "gitlab" => List("X-Gitlab-Event" -> event, "X-Gitlab-Token" -> secret)
          case _ => List("X-Forgejo-Event" -> event, "X-Forgejo-Signature" -> sig)
        }
        env.send(
          Request[IO](
            Method.POST,
            Uri.unsafeFromString(s"/hooks/scm/$repoId")
          ).withEntity(body.noSpaces).putHeaders(hs*)
        )
      }
      (at, t, hook)
    }
  }

  private def detail(env: Env, at: String, t: TaskDto) =
    env.get(at, s"/api/tasks/${t.id}").map(_._2.as[TaskDetailDto].toOption.get)

  withEnv("Bitbucket: pullrequest:created・fulfilled でプルリクエストをリンクし、マージにする") { env =>
    def pr(key: String, state: String) = Json.obj(
      "pullrequest" -> Json.obj(
        "id" -> 12.asJson,
        "title" -> "日時の直接入力".asJson,
        "description" -> s"$key の直し".asJson,
        "state" -> state.asJson,
        "links" -> Json.obj("html" -> Json.obj("href" -> "https://bitbucket.org/team/app/pull-requests/12".asJson)),
        "source" -> Json.obj(
          "branch" -> Json.obj("name" -> "topic".asJson),
          "commit" -> Json.obj("hash" -> "abc123".asJson)
        )
      ),
      "repository" -> Json.obj("full_name" -> "team/app".asJson)
    )
    for {
      s <- setup(env, "bitbucket")
      (at, t, hook) = s
      c <- hook("pullrequest:created", pr(t.key, "OPEN"))
      _ = assertEquals(c._2.hcursor.get[Int]("linked").toOption, Some(1), c.toString)
      d1 <- detail(env, at, t)
      _ = assertEquals(
        d1.pulls.map(x => (x.number, x.state, x.url, x.branch)),
        List((12, "open", "https://bitbucket.org/team/app/pull-requests/12", Some("topic")))
      )
      _ <- hook("pullrequest:fulfilled", pr(t.key, "MERGED"))
      d2 <- detail(env, at, t)
      _ = assertEquals(d2.pulls.map(_.state), List("merged"))
      // コメントのイベントはプルリクエストとして読まない
      cm <- hook("pullrequest:comment_created", pr(t.key, "OPEN"))
      _ = assertEquals(cm._2.hcursor.get[Int]("linked").toOption, Some(0), cm.toString)
    } yield ()
  }

  withEnv("GitLab: Merge Request Hook でマージリクエストをリンクする（ブランチ名のタスクID）") { env =>
    for {
      s <- setup(env, "gitlab")
      (at, t, hook) = s
      c <- hook(
        "Merge Request Hook",
        Json.obj(
          "object_attributes" -> Json.obj(
            "iid" -> 5.asJson,
            "title" -> "直す".asJson,
            "description" -> "".asJson,
            "url" -> "https://gitlab.example.com/team/app/-/merge_requests/5".asJson,
            "state" -> "opened".asJson,
            "source_branch" -> s"${t.key.toLowerCase}-fix".asJson,
            "last_commit" -> Json.obj("id" -> "def456".asJson)
          ),
          "project" -> Json.obj("path_with_namespace" -> "team/app".asJson)
        )
      )
      _ = assertEquals(c._2.hcursor.get[Int]("linked").toOption, Some(1), c.toString)
      d <- detail(env, at, t)
      _ = assertEquals(d.pulls.map(x => (x.number, x.state)), List((5, "open")))
    } yield ()
  }

  withEnv("ブランチ: GitHub の push でリンクし（何度でも 1 つ）、delete で消した印を付ける") { env =>
    def push(branch: String, after: String, created: Boolean, deleted: Boolean) = Json.obj(
      "ref" -> s"refs/heads/$branch".asJson,
      "after" -> after.asJson,
      "created" -> created.asJson,
      "deleted" -> deleted.asJson,
      "commits" -> Json.arr(),
      "repository" -> Json.obj("full_name" -> "team/app".asJson, "html_url" -> "https://github.com/team/app".asJson)
    )
    for {
      s <- setup(env, "github")
      (at, t, hook) = s
      branch = s"${t.key}-日時の直接入力"
      p1 <- hook("push", push(branch, "a1", created = true, deleted = false))
      _ = assertEquals(p1._2.hcursor.get[Int]("linked").toOption, Some(1), p1.toString)
      p2 <- hook("push", push(branch, "a2", created = false, deleted = false))
      _ = assertEquals(p2._2.hcursor.get[Int]("linked").toOption, Some(0), "2 回目は新しいリンクにならない")
      // タスクIDの無いブランチ・タグはリンクしない
      _ <- hook("push", push("main", "a3", created = false, deleted = false))
      _ <- hook(
        "push",
        push(branch, "a4", created = false, deleted = false).deepMerge(Json.obj("ref" -> s"refs/tags/${t.key}".asJson))
      )
      d1 <- detail(env, at, t)
      _ = assertEquals(
        d1.branches.map(b => (b.name, b.url, b.deleted)),
        List((
          branch,
          s"https://github.com/team/app/tree/${t.key}-%E6%97%A5%E6%99%82%E3%81%AE%E7%9B%B4%E6%8E%A5%E5%85%A5%E5%8A%9B",
          false
        ))
      )
      _ <- hook(
        "delete",
        Json.obj(
          "ref" -> branch.asJson,
          "ref_type" -> "branch".asJson,
          "repository" -> Json.obj("full_name" -> "team/app".asJson)
        )
      )
      d2 <- detail(env, at, t)
      _ = assertEquals(d2.branches.map(b => (b.name, b.deleted)), List((branch, true)))
      // 同じ名前で作り直すと、消した印が外れる
      _ <- hook(
        "create",
        Json.obj(
          "ref" -> branch.asJson,
          "ref_type" -> "branch".asJson,
          "repository" -> Json.obj("full_name" -> "team/app".asJson)
        )
      )
      d3 <- detail(env, at, t)
      _ = assertEquals(d3.branches.map(_.deleted), List(false))
    } yield ()
  }

  withEnv("ブランチ: Bitbucket の push（new・old）と、spiwakawaka の push・delete") { env =>
    def change(newName: Option[String], oldName: Option[String]) = Json.obj(
      "push" -> Json.obj("changes" -> Json.arr(Json.obj(
        "new" -> newName.fold(Json.Null)(n => Json.obj("type" -> "branch".asJson, "name" -> n.asJson)),
        "old" -> oldName.fold(Json.Null)(n => Json.obj("type" -> "branch".asJson, "name" -> n.asJson)),
        "commits" -> Json.arr()
      ))),
      "repository" -> Json.obj(
        "full_name" -> "team/app".asJson,
        "links" -> Json.obj("html" -> Json.obj("href" -> "https://bitbucket.org/team/app".asJson))
      )
    )
    for {
      s <- setup(env, "bitbucket")
      (at, t, hook) = s
      _ <- hook("repo:push", change(Some(s"feature/${t.key}"), None))
      d1 <- detail(env, at, t)
      _ = assertEquals(
        d1.branches.map(b => (b.name, b.url, b.deleted)),
        List((s"feature/${t.key}", s"https://bitbucket.org/team/app/branch/feature/${t.key}", false))
      )
      _ <- hook("repo:push", change(None, Some(s"feature/${t.key}")))
      d2 <- detail(env, at, t)
      _ = assertEquals(d2.branches.map(_.deleted), List(true))
      s2 <- setup(env, "spiwakawaka")
      (at2, t2, hook2) = s2
      repo = Json.obj("full_name" -> "team/app".asJson, "html_url" -> "https://git.example.com/team/app".asJson)
      _ <- hook2(
        "push",
        Json.obj(
          "ref" -> s"refs/heads/${t2.key}".asJson,
          "before" -> ("0" * 40).asJson,
          "after" -> "b1".asJson,
          "commits" -> Json.arr(),
          "repository" -> repo
        )
      )
      d3 <- detail(env, at2, t2)
      _ = assertEquals(
        d3.branches.map(b => (b.name, b.url)),
        List((t2.key, s"https://git.example.com/team/app/tree/${t2.key}"))
      )
      _ <- hook2("delete", Json.obj("ref" -> t2.key.asJson, "ref_type" -> "branch".asJson, "repository" -> repo))
      d4 <- detail(env, at2, t2)
      _ = assertEquals(d4.branches.map(_.deleted), List(true))
    } yield ()
  }
}
