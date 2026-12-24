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

/** 全プロジェクト共通のリポジトリ連携（Bitbucket の一括監視. API は偽物. DB を使う（ApiDbSuite））。 */
class ScmSharedSpec extends ApiDbSuite {

  private val base = "https://1.1.1.1"

  /** 偽のリポジトリ. commits は（sha, メッセージ）、pulls は（番号, 題名, 状態）. */
  private case class Repo(updated: Instant,
                          commits: List[(String, String)] = Nil,
                          pulls: List[(Int, String, String)] = Nil)
  private val repos = new AtomicReference(Map.empty[String, Repo])

  /** 届いた要求（リポジトリごとのもの. owner/repo/種類）と、返す失敗. */
  private val seen = new AtomicReference(List.empty[String])
  private val failure = new AtomicReference(Option.empty[Status])

  override protected def scmApp: HttpApp[IO] = HttpApp[IO] { req =>
    def values(vs: Iterable[Json]) = Response[IO](Status.Ok).withEntity(Json.obj("values" -> vs.toList.asJson))
    val path = req.uri.path.renderString.stripPrefix("/2.0/repositories/")
    IO(failure.get.fold(path.split('/').toList match {
      case List(owner) =>
        values(repos.get.toList.filter(_._1.startsWith(owner + "/")).sortBy(_._2.updated).reverse.map((n, r) =>
          Json.obj("full_name" -> n.asJson, "updated_on" -> r.updated.toString.asJson)
        ))
      case List(o, n, kind) =>
        seen.updateAndGet(path :: _)
        repos.get.get(s"$o/$n").fold(Response[IO](Status.NotFound))(r =>
          kind match {
            case "commits" => values(r.commits.map((sha, m) =>
                Json.obj("hash" -> sha.asJson, "message" -> m.asJson, "date" -> r.updated.toString.asJson)
              ))
            case "pullrequests" => values(r.pulls.map((id, t, st) =>
                Json.obj(
                  "id" -> id.asJson,
                  "title" -> t.asJson,
                  "state" -> st.asJson,
                  "updated_on" -> r.updated.toString.asJson
                )
              ))
            case _ => Response[IO](Status.NotFound)
          }
        )
      case _ => Response[IO](Status.NotFound)
    })(s => Response[IO](s)))
  }

  /** 管理者 1 人と、プロジェクト・タスクを作る道具. */
  private final class World(val env: Env, val admin: String, val owner: String) {
    def project(prefix: String): IO[UUID] =
      env.post(admin, "/api/projects", CreateProjectReq(TestKeys.project(prefix), prefix, None).asJson)
        .map(_._2.hcursor.get[UUID]("id").toOption.get)
    def task(pid: UUID, fields: Map[String, Json] = Map.empty): IO[TaskDto] =
      env.post(admin, s"/api/projects/$pid/tasks", CreateTaskReq("タスク", fields = fields).asJson)
        .map(_._2.as[TaskDto].toOption.get)
    def detail(t: TaskDto): IO[TaskDetailDto] =
      env.get(admin, s"/api/tasks/${t.id}").map(_._2.as[TaskDetailDto].toOption.get)
    def shas(t: TaskDto): IO[Set[String]] = detail(t).map(_.commits.map(_.sha).toSet)
    val req: RepoReq = RepoReq("bitbucket", owner, base, Some(s"$base/2.0"), None, Some("tok"), Some(true))
    def connect(path: String, r: RepoReq = req): IO[UUID] = env.post(admin, path, r.asJson).map { x =>
      assertEquals(x._1, Status.Created, x.toString)
      x._2.hcursor.get[UUID]("id").toOption.get
    }
    def poll(id: UUID): IO[Int] = {
      seen.set(Nil)
      env.post(admin, s"/api/repos/$id/poll", Json.obj()).map { x =>
        assertEquals(x._1, Status.Ok, x.toString)
        x._2.hcursor.get[Int]("linked").toOption.get
      }
    }
    def keys(pid: UUID, key: String, token: String = admin): IO[Status] =
      env.put(token, s"/api/admin/scm/projects/$pid/keys", ScmKeys(List(key)).asJson).map(_._1)
    def usage(pid: UUID, u: ScmUsage): IO[Status] =
      env.put(admin, s"/api/projects/$pid/scm", u.asJson).map(_._1)
  }

  private def withWorld(name: String)(f: World => IO[Unit]): Unit = withEnv(name)(env =>
    env.user("管理 花子").flatMap { (u, token) =>
      failure.set(None)
      env.users.update(u.id, Some(true), None) *>
        f(new World(env, token, "t" + UUID.randomUUID().toString.take(8)))
    }
  )

  withWorld("共通の接続: キーでそれぞれのプロジェクトに、移行元のキーは登録したプロジェクトのすべてに結び付ける") { w =>
    for {
      a <- w.project("A")
      b <- w.project("B")
      legacy = TestKeys.project("L")
      field = (pid: UUID) =>
        w.env.post(
          w.admin,
          s"/api/projects/$pid/fields",
          CustomFieldReq("JIRAキー", FieldKind.Text, Nil, required = false, scmKey = Some(true)).asJson
        ).map(_._2.as[CustomFieldDto].toOption.get.id.toString)
      fa <- field(a)
      fb <- field(b)
      a1 <- w.task(a)
      b1 <- w.task(b)
      aj <- w.task(a, Map(fa -> s"$legacy-7".asJson))
      bj <- w.task(b, Map(fb -> s"https://x.test/browse/$legacy-7".asJson))
      other <- w.task(b, Map(fb -> s"$legacy-70".asJson))
      now <- IO.realTimeInstant
      _ = repos.set(Map(s"${w.owner}/app" -> Repo(
        now,
        List("c1" -> s"${a1.key} と ${b1.key}", "c2" -> s"$legacy-7 直す"),
        List((3, s"${b1.key} 画面", "OPEN"))
      )))
      id <- w.connect("/api/admin/scm/repos")
      // 登録していなければ、フィールドに書いただけでは結び付けない. 別のキーの登録でも同じ
      _ <- w.keys(b, TestKeys.project("Z")).map(assertEquals(_, Status.NoContent))
      _ <- w.poll(id).map(assertEquals(_, 3))
      _ <- w.shas(aj).map(assertEquals(_, Set.empty[String]))
      _ <- w.shas(bj).map(assertEquals(_, Set.empty[String]))
      // 片方に登録すると、そのプロジェクトだけ
      _ <- w.keys(a, s" ${legacy.toLowerCase}- ").map(assertEquals(_, Status.NoContent))
      _ = repos.updateAndGet(_.view.mapValues(r => r.copy(updated = now.plusSeconds(5))).toMap)
      _ <- w.poll(id).map(assertEquals(_, 1))
      _ <- w.shas(bj).map(assertEquals(_, Set.empty[String]))
      _ <- w.keys(b, legacy)
      _ = repos.updateAndGet(_.view.mapValues(r => r.copy(updated = now.plusSeconds(10))).toMap)
      _ <- w.poll(id).map(assertEquals(_, 1))
      _ <- w.shas(a1).map(assertEquals(_, Set("c1")))
      _ <- w.detail(b1).map(d => assertEquals((d.commits.map(_.sha), d.pulls.map(_.number)), (List("c1"), List(3))))
      _ <- w.shas(aj).map(assertEquals(_, Set("c2")))
      _ <- w.shas(bj).map(assertEquals(_, Set("c2")))
      _ <- w.shas(other).map(assertEquals(_, Set.empty[String]))
      adm <- w.env.get(w.admin, "/api/admin/scm").map(_._2.as[AdminScmDto].toOption.get)
      _ = assertEquals(adm.repos.find(_.repo.id == id).map(x => (x.tasks, x.projects)), Some((4, 2)))
      _ = assertEquals(adm.projects.find(_.projectId == b).map(_.keys), Some(List(legacy)))
      // メンバーでないプロジェクトも、システム管理者は一覧から登録できる
      sys <- w.env.user("別の管理者")
      _ <- w.env.users.update(sys._1.id, Some(true), None)
      seen <- w.env.get(sys._2, "/api/admin/scm").map(_._2.as[AdminScmDto].toOption.get)
      _ = assertEquals(seen.projects.find(_.projectId == b).map(p => (p.keys, p.visible)), Some((List(legacy), false)))
      _ <- w.keys(b, legacy, sys._2).map(assertEquals(_, Status.NoContent))
      // 登録できるのはシステム管理者だけ（プロジェクトの管理者は、登録されたキーを見るだけ）
      m <- w.env.user("一般 四郎")
      _ <-
        w.env.put(w.admin, s"/api/projects/$a/members", Json.obj("userId" -> m._1.id.asJson, "role" -> "admin".asJson))
      _ <- w.keys(a, "OTHER", m._2).map(assertEquals(_, Status.Forbidden))
      _ <- w.env.get(m._2, s"/api/projects/$a/scm").map(x =>
        assertEquals(x._2.as[ProjectScmDto].map(_.keys), Right(List(legacy)))
      )
      _ <- w.keys(a, "1BAD").map(assertEquals(_, Status.BadRequest))
      _ <- w.keys(UUID.randomUUID(), legacy).map(assertEquals(_, Status.NotFound))
    } yield ()
  }

  withWorld("使い方: 使わない・選んだリポジトリだけにすると、結び付けず、見せない") { w =>
    for {
      off <- w.project("F")
      some <- w.project("S")
      t1 <- w.task(off)
      t2 <- w.task(some)
      now <- IO.realTimeInstant
      msg = s"${t1.key} ${t2.key}"
      _ = repos.set(Map(
        s"${w.owner}/app" -> Repo(now, List("app1" -> msg)),
        s"${w.owner}/lib" -> Repo(now, List("lib1" -> msg))
      ))
      id <- w.connect("/api/admin/scm/repos")
      _ <- w.poll(id).map(assertEquals(_, 4))
      _ <- w.usage(off, ScmUsage(ScmUsage.Off)).map(assertEquals(_, Status.NoContent))
      _ <- w.usage(some, ScmUsage(ScmUsage.Selected, List(s"${w.owner.toUpperCase}/App"))).map(
        assertEquals(_, Status.NoContent)
      )
      _ <- w.usage(some, ScmUsage(ScmUsage.Selected, Nil)).map(assertEquals(_, Status.BadRequest))
      // すでに結び付いたものも見せない
      _ <- w.shas(t1).map(assertEquals(_, Set.empty[String]))
      _ <- w.shas(t2).map(assertEquals(_, Set("app1")))
      _ = repos.set(Map(
        s"${w.owner}/app" -> Repo(now, List("app2" -> msg)),
        s"${w.owner}/lib" -> Repo(now, List("lib2" -> msg))
      ))
      _ <- w.poll(id).map(assertEquals(_, 1))
      // 「使う」に戻すと、結び付いていたものがまた見える
      _ <- w.usage(off, ScmUsage.default)
      _ <- w.shas(t1).map(assertEquals(_, Set("app1", "lib1")))
      _ <- w.shas(t2).map(assertEquals(_, Set("app1", "app2")))
    } yield ()
  }

  withWorld("プロジェクトの連携と同じリポジトリでは、プロジェクトの連携を優先し、二重に結び付けない") { w =>
    for {
      a <- w.project("A")
      b <- w.project("B")
      t <- w.task(a)
      u <- w.task(b)
      now <- IO.realTimeInstant
      msg = s"${t.key} ${u.key}"
      name = s"${w.owner}/app"
      _ = repos.set(Map(name -> Repo(now, List("c1" -> msg), List((1, msg, "OPEN")))))
      id <- w.connect("/api/admin/scm/repos")
      _ <- w.poll(id).map(assertEquals(_, 4))
      own <- w.connect(s"/api/projects/$a/repos", w.req.copy(name = name, allRepos = None))
      _ <- w.poll(own).map(assertEquals(_, 0))
      _ <- w.detail(t).map(d => assertEquals((d.commits.size, d.pulls.size), (1, 1)))
      // プロジェクトの連携があるプロジェクトには、共通の接続からは結び付けない（ほかのプロジェクトには結び付ける）
      _ = repos.set(Map(name -> Repo(now, List("c2" -> msg))))
      _ <- w.poll(id).map(assertEquals(_, 1))
      _ <- w.shas(t).map(assertEquals(_, Set("c1")))
      _ <- w.shas(u).map(assertEquals(_, Set("c1", "c2")))
      // プロジェクトの連携が引き取ったので、共通の接続を消しても、そのプロジェクトのものは残る
      _ <- w.env.delete(w.admin, s"/api/repos/$id")
      _ <- w.shas(t).map(assertEquals(_, Set("c1")))
      _ <- w.shas(u).map(assertEquals(_, Set.empty[String]))
    } yield ()
  }

  withWorld("共通にする・戻す: ID と結び付いたものを保ち、管理者だけが扱える. 範囲の重なりは断る") { w =>
    for {
      a <- w.project("A")
      b <- w.project("B")
      t <- w.task(a)
      u <- w.task(b)
      now <- IO.realTimeInstant
      _ = repos.set(Map(s"${w.owner}/app" -> Repo(now, List("c1" -> s"${t.key} ${u.key}"))))
      id <- w.connect(s"/api/projects/$a/repos")
      _ <- w.poll(id).map(assertEquals(_, 1))
      // プロジェクトの管理者でも、システム管理者でなければ共通にできず、共通のものは見えない
      m <- w.env.user("一般 次郎")
      (mu, mt) = m
      _ <- w.env.put(w.admin, s"/api/projects/$a/members", Json.obj("userId" -> mu.id.asJson, "role" -> "admin".asJson))
      _ <- w.env.post(mt, s"/api/admin/scm/repos/$id/share", Json.obj()).map(x => assertEquals(x._1, Status.Forbidden))
      _ <- w.env.get(mt, "/api/admin/scm").map(x => assertEquals(x._1, Status.Forbidden))
      _ <- w.env.post(mt, "/api/admin/scm/repos", w.req.asJson).map(x => assertEquals(x._1, Status.Forbidden))
      _ <- w.env.post(w.admin, s"/api/admin/scm/repos/$id/share", Json.obj()).map(x =>
        assertEquals(x._1, Status.NoContent)
      )
      _ <- w.env.post(mt, s"/api/repos/$id/poll", Json.obj()).map(x => assertEquals(x._1, Status.NotFound))
      _ <- w.env.delete(mt, s"/api/repos/$id").map(x => assertEquals(x._1, Status.NotFound))
      _ <- w.env.get(w.admin, s"/api/projects/$a/repos").map(x => assertEquals(x._2, Json.arr()))
      _ <- w.shas(t).map(assertEquals(_, Set("c1")))
      _ <- w.poll(id).map(assertEquals(_, 1))
      _ <- w.shas(u).map(assertEquals(_, Set("c1")))
      // 同じ範囲（配下の 1 つも）は、もう 1 つ共通にできない
      _ <- w.env.post(
        w.admin,
        "/api/admin/scm/repos",
        w.req.copy(name = s"${w.owner}/app", allRepos = None).asJson
      ).map(x => assertEquals(x._1, Status.Conflict))
      // プロジェクトの設定には、トークン・Webhook の URL を出さない
      _ <- w.env.get(w.admin, s"/api/projects/$b/scm").map { x =>
        assert(x._2.noSpaces.contains(w.owner))
        assert(!x._2.noSpaces.contains("/hooks/scm/"), x._2.noSpaces)
      }
      _ <- w.env.post(w.admin, s"/api/admin/scm/repos/$id/unshare", UnshareRepoReq(a).asJson).map(x =>
        assertEquals(x._1, Status.NoContent)
      )
      _ <- w.shas(t).map(assertEquals(_, Set("c1")))
      _ <- w.shas(u).map(assertEquals(_, Set("c1")))
    } yield ()
  }

  withWorld("定期の読み方: 更新のあったリポジトリだけコミットを読み、回数の上限では待ってから続ける") { w =>
    for {
      a <- w.project("A")
      t <- w.task(a)
      now <- IO.realTimeInstant
      old = now.minusSeconds(3600)
      quiet = now.minusSeconds(60L * 86400)
      app = Repo(old, List("c1" -> t.key))
      _ = repos.set(Map(s"${w.owner}/app" -> app, s"${w.owner}/old" -> Repo(quiet, List("c0" -> t.key))))
      id <- w.connect("/api/admin/scm/repos")
      _ <- w.poll(id).map(assertEquals(_, 1))
      _ = assert(!seen.get.contains(s"${w.owner}/old/commits"), "長く動いていないリポジトリのコミットは読まない")
      _ <- w.poll(id).map(assertEquals(_, 0))
      _ = assertEquals(seen.get.filter(_.endsWith("/commits")), Nil)
      // 上限に当たったら、わけと次に読む時刻を残し、定期の取り込みの対象から外す
      polls = w.env.integ.pollableRepos.map(_.exists(_.id == id))
      _ <- polls.map(assert(_))
      _ = failure.set(Some(Status.TooManyRequests))
      _ <- w.env.post(w.admin, s"/api/repos/$id/poll", Json.obj()).map { x =>
        assertEquals(x._1, Status.TooManyRequests)
        assert(x._2.noSpaces.contains("SKEA-5030"), x._2.noSpaces)
      }
      _ <- w.env.integ.repo(id).map(r => assert(r.exists(_.lastError.isDefined)))
      _ <- polls.map(x => assert(!x))
      // 続きは、失敗の間に更新されたものから
      _ = failure.set(None)
      _ = repos.set(Map(s"${w.owner}/app" -> app.copy(updated = now.plusSeconds(5), commits = List("c2" -> t.key))))
      _ <- w.poll(id).map(assertEquals(_, 1))
      _ <- w.env.integ.repo(id).map(r => assertEquals(r.flatMap(_.lastError), None))
      _ <- polls.map(assert(_))
    } yield ()
  }

  withWorld("止まった連携の知らせ: 認証の失敗はすぐ、ほかは 1 時間続いたら出し、直れば消える. 管理者だけが読める") { w =>
    import doobie.implicits.*
    import doobie.postgres.implicits.*
    for {
      a <- w.project("A")
      now <- IO.realTimeInstant
      _ = repos.set(Map(s"${w.owner}/app" -> Repo(now)))
      id <- w.connect(s"/api/projects/$a/repos")
      alert = w.env.get(w.admin, "/api/admin/scm/alerts").map(
        _._2.as[List[ScmAlertDto]].toOption.get.find(_.id == id)
      )
      fail = (st: Status) => {
        failure.set(Some(st))
        w.env.post(w.admin, s"/api/repos/$id/poll", Json.obj()).map(x => assert(!x._1.isSuccess, x.toString))
      }
      _ <- w.poll(id)
      _ <- alert.map(assertEquals(_, None))
      // トークンの期限切れ
      _ <- fail(Status.Unauthorized)
      _ <- alert.map(x => assertEquals(x.map(y => (y.auth, y.projectKey.isDefined)), Some((true, true))))
      m <- w.env.user("一般 三郎")
      _ <- w.env.get(m._2, "/api/admin/scm/alerts").map(x => assertEquals(x._1, Status.Forbidden))
      // トークンを入れ直すと、次の取り込みを待たずに消える
      _ <- w.env.put(w.admin, s"/api/repos/$id", w.req.copy(token = Some("new")).asJson).map(x =>
        assertEquals(x._1, Status.NoContent)
      )
      _ <- alert.map(assertEquals(_, None))
      // 相手の一時の失敗は、1 時間続くまで出さない
      _ <- fail(Status.InternalServerError)
      _ <- alert.map(assertEquals(_, None))
      _ <- sql"update scm_repo set last_polled_at = now() - interval '61 minutes' where id = $id".update.run.transact(
        w.env.xa
      )
      _ <- alert.map(x => assertEquals(x.map(_.auth), Some(false)))
      _ = failure.set(None)
      _ <- w.poll(id)
      _ <- alert.map(assertEquals(_, None))
    } yield ()
  }
}
