package skea.api

import cats.effect.IO
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityEncoder.*
import skea.shared.*

import java.time.Instant
import java.util.UUID
import java.util.concurrent.atomic.AtomicReference
import scala.concurrent.duration.*

/** 定期の取り込みで、Webhook が無くてもプルリクエストを取り込む（一括監視の Bitbucket. API は偽物. DB を使う（ApiDbSuite））。 */
class ScmPollPullsSpec extends ApiDbSuite {

  private val base = "https://1.1.1.1"

  private case class Pr(id: Int, title: String, state: String, updated: Instant)

  /** リポジトリ → プルリクエスト（None なら 500 を返す）。 */
  private val pulls = new AtomicReference(Map.empty[String, Option[List[Pr]]])

  override protected def scmApp: HttpApp[IO] = HttpApp[IO] { req =>
    def values(vs: List[Json]) = IO.pure(Response[IO](Status.Ok).withEntity(Json.obj("values" -> vs.asJson)))
    val prefix = "/2.0/repositories/"
    req.uri.path.renderString.stripPrefix(prefix).split('/').toList match {
      case List("team") => values(pulls.get.keys.toList.sorted.map(n => Json.obj("full_name" -> n.asJson)))
      case List(_, _, "commits") => values(Nil)
      case List(o, n, "pullrequests") =>
        pulls.get.get(s"$o/$n").flatten.fold(IO.pure(Response[IO](Status.InternalServerError)))(ps =>
          values(ps.map(p =>
            Json.obj(
              "id" -> p.id.asJson,
              "title" -> p.title.asJson,
              "state" -> p.state.asJson,
              "updated_on" -> p.updated.toString.asJson,
              "links" -> Json.obj("html" -> Json.obj("href" -> s"$base/$o/$n/pull-requests/${p.id}".asJson)),
              "source" -> Json.obj("branch" -> Json.obj("name" -> "topic".asJson))
            )
          ))
        )
      case _ => IO.pure(Response[IO](Status.NotFound))
    }
  }

  withEnv("定期の取り込み: 新しいプルリクエストと状態の変化を取り込み、読めなかった分は次の回で拾う") { env =>
    val pkey = TestKeys.project("Q")
    for {
      a <- env.user("取り込み 五郎")
      (adm, at) = a
      _ <- env.users.update(adm.id, Some(true), None)
      p <- env.post(at, "/api/projects", CreateProjectReq(pkey, "定期", None).asJson)
      pid = p._2.hcursor.get[UUID]("id").toOption.get
      ts <- (1 to 4).toList.foldLeft(IO.pure(List.empty[TaskDto]))((acc, i) =>
        acc.flatMap(l =>
          env.post(at, s"/api/projects/$pid/tasks", CreateTaskReq(s"タスク $i").asJson)
            .map(x => l :+ x._2.as[TaskDto].toOption.get)
        )
      )
      r <- env.post(
        at,
        s"/api/projects/$pid/repos",
        RepoReq("bitbucket", "team", base, Some(s"$base/2.0"), None, Some("tok"), Some(true)).asJson
      )
      repoId = r._2.hcursor.get[UUID]("id").toOption.get
      poll = env.post(at, s"/api/repos/$repoId/poll", Json.obj()).map { x =>
        assertEquals(x._1, Status.Ok, x.toString)
        x._2.hcursor.get[Int]("linked").toOption.get
      }
      pullsOf = (i: Int) =>
        env.get(at, s"/api/tasks/${ts(i).id}").map(_._2.as[TaskDetailDto].toOption.get.pulls)
      merged = (i: Int) =>
        env.get(at, s"/api/tasks/${ts(i).id}/history").map(_._2.noSpaces)
          .map(h => h.contains("がマージされました") || h.contains("pull.merged"))
      now <- IO.realTimeInstant
      ago = (d: FiniteDuration) => now.minusSeconds(d.toSeconds)
      open = Pr(1, s"${ts(0).key} 開いている", "OPEN", ago(2.hours))
      quiet = Pr(2, s"${ts(1).key} 数日前にマージ", "MERGED", ago(3.days))
      old = Pr(3, s"${ts(2).key} 期間の外", "MERGED", ago(30.days))
      other = Pr(1, s"${ts(3).key} 別のリポジトリ", "OPEN", ago(1.hour))

      // team/lib は読めない: ほかのリポジトリの分は取り込む
      _ = pulls.set(Map("team/app" -> Some(List(open, quiet, old)), "team/lib" -> None))
      n1 <- poll
      _ = assertEquals(n1, 2)
      p1 <- pullsOf(0)
      _ = assertEquals(p1.map(x => (x.repoName, x.number, x.state)), List(("team/app", 1, "open")))
      _ <- pullsOf(1).map(x => assertEquals(x.map(_.state), List("merged")))
      _ <- merged(1).map(x => assert(!x, "古いマージでは出来事を出さない"))
      _ <- pullsOf(2).map(x => assertEquals(x, Nil))
      _ <- pullsOf(3).map(x => assertEquals(x, Nil))

      // team/lib が読めるようになれば、前の回の分も拾う. 変わっていないものは数えず、更新の日時も動かさない
      _ = pulls.set(Map("team/app" -> Some(List(open, quiet, old)), "team/lib" -> Some(List(other))))
      n2 <- poll
      _ = assertEquals(n2, 1)
      _ <- pullsOf(3).map(x => assertEquals(x.map(y => (y.repoName, y.state)), List(("team/lib", "open"))))
      _ <- pullsOf(0).map(x => assertEquals(x.map(_.updatedAt), p1.map(_.updatedAt)))

      // open → merged は出来事を出す. open → declined は closed
      _ = pulls.set(Map(
        "team/app" -> Some(List(open.copy(state = "MERGED", updated = now), quiet, old)),
        "team/lib" -> Some(List(other.copy(state = "DECLINED", updated = now)))
      ))
      n3 <- poll
      _ = assertEquals(n3, 0)
      _ <- pullsOf(0).map(x => assertEquals(x.map(_.state), List("merged")))
      _ <- merged(0).map(x => assert(x, "マージの出来事"))
      _ <- pullsOf(3).map(x => assertEquals(x.map(_.state), List("closed")))
    } yield ()
  }
}
