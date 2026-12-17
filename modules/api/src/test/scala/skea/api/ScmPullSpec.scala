package skea.api

import cats.effect.IO
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import sbirds.auth.Crypto
import skea.shared.*

import java.util.UUID

/** リポジトリの Webhook: プルリクエストをタスクにリンクし、CI の結果とマージを受け取る。DB を使う（ApiDbSuite）。 */
class ScmPullSpec extends ApiDbSuite {

  withEnv("pull_request でタスクにリンクし、workflow_run で CI を付け、マージで pull.merged を出す") { env =>
    val pkey = "P" + UUID.randomUUID().toString.filter(_.isLetter).toUpperCase.take(6)
    def hook(repoId: UUID, secret: String, event: String, body: Json) = {
      val bytes = body.noSpaces.getBytes("UTF-8")
      env.send(
        Request[IO](Method.POST, Uri.unsafeFromString(s"/hooks/scm/$repoId")).withEntity(body.noSpaces).putHeaders(
          "X-Forgejo-Event" -> event,
          "X-Forgejo-Signature" -> Crypto.hmacHex(secret, bytes)
        )
      )
    }
    def pr(key: String, state: String, merged: Boolean, sha: String) = Json.obj(
      "action" -> (if state == "open" then "opened" else "closed").asJson,
      "pull_request" -> Json.obj(
        "number" -> 7.asJson,
        "title" -> s"$key ログイン".asJson,
        "body" -> "".asJson,
        "html_url" -> "https://git.example.com/team/app/pulls/7".asJson,
        "state" -> state.asJson,
        "merged" -> merged.asJson,
        "head" -> Json.obj("ref" -> "topic".asJson, "sha" -> sha.asJson)
      ),
      "repository" -> Json.obj("full_name" -> "team/app".asJson)
    )
    for {
      a <- env.user("連携 一郎")
      (adm, at) = a
      _ <- env.users.update(adm.id, Some(true), None)
      p <- env.post(at, "/api/projects", CreateProjectReq(pkey, "連携", None).asJson)
      pid = p._2.hcursor.get[UUID]("id").toOption.get
      t <- env.post(at, s"/api/projects/$pid/tasks", CreateTaskReq("ログイン").asJson).map(_._2.as[TaskDto].toOption.get)
      r <- env.post(
        at,
        s"/api/projects/$pid/repos",
        RepoReq("spiwakawaka", "team/app", "https://git.example.com/team/app", None, None, None, None).asJson
      )
      repoId = r._2.hcursor.get[UUID]("id").toOption.get
      secret = r._2.hcursor.get[String]("secret").toOption.get
      opened <- hook(repoId, secret, "pull_request", pr(t.key, "open", false, "aaa"))
      _ = assertEquals(opened._2.hcursor.get[Int]("linked").toOption, Some(1), opened.toString)
      run = (name: String, conclusion: String, n: Int) =>
        hook(
          repoId,
          secret,
          "workflow_run",
          Json.obj(
            "workflow_run" -> Json.obj(
              "name" -> name.asJson,
              "head_sha" -> "aaa".asJson,
              "conclusion" -> conclusion.asJson,
              "html_url" -> s"https://git.example.com/team/app/actions/runs/$n".asJson
            ),
            "repository" -> Json.obj("full_name" -> "team/app".asJson)
          )
        )
      ci <- run("build", "success", 1)
      _ = assertEquals(ci._2.hcursor.get[Int]("linked").toOption, Some(1), ci.toString)
      d1 <- env.get(at, s"/api/tasks/${t.id}").map(_._2.as[TaskDetailDto].toOption.get)
      _ = assertEquals(d1.pulls.map(x => (x.number, x.state, x.ciState)), List((7, "open", Some("success"))))
      // ワークフローが複数あるとき、失敗は後から届いたほかの成功で消えない。同じワークフローのやり直しの成功では消える
      _ <- run("lint", "failure", 2)
      _ <- run("test", "success", 3)
      d1b <- env.get(at, s"/api/tasks/${t.id}").map(_._2.as[TaskDetailDto].toOption.get)
      _ = assertEquals(
        d1b.pulls.map(x => (x.ciState, x.ciUrl)),
        List((Some("failure"), Some("https://git.example.com/team/app/actions/runs/2")))
      )
      _ <- run("lint", "success", 4)
      d1c <- env.get(at, s"/api/tasks/${t.id}").map(_._2.as[TaskDetailDto].toOption.get)
      _ = assertEquals(d1c.pulls.map(_.ciState), List(Some("success")))
      bad <- hook(repoId, "wrong", "pull_request", pr(t.key, "open", false, "aaa"))
      _ = assertEquals(bad._1, Status.Unauthorized)
      _ <- hook(repoId, secret, "pull_request", pr(t.key, "closed", true, "bbb"))
      d2 <- env.get(at, s"/api/tasks/${t.id}").map(_._2.as[TaskDetailDto].toOption.get)
      _ = assertEquals(d2.pulls.map(x => (x.state, x.ciState)), List(("merged", None)), "先頭が変わったら CI を消す")
      kinds <- env.get(at, s"/api/tasks/${t.id}/history").map(_._2.noSpaces)
      _ = assert(kinds.contains("プルリクエスト #7 がマージされました") || kinds.contains("pull.merged"), kinds.take(500))
      _ = assertEquals(skea.core.Automation.Trigger.eventType(EventKind.PullMerged), Some("pull_merged"))
    } yield ()
  }
}
