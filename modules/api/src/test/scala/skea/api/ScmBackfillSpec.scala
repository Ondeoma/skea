package skea.api

import cats.effect.IO
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityEncoder.*
import skea.shared.*

import java.util.UUID
import scala.concurrent.duration.*

/**
 * リポジトリの過去の分の取り込み（Bitbucket の Atlassian の API トークン〈メールアドレス:トークン〉. DB を使う（ApiDbSuite））。
 * 宛先の確かめ（NetGuard）で名前を引かないよう、URL は公開のアドレスの形にし、API は偽物で返す。
 */
class ScmBackfillSpec extends ApiDbSuite {

  private val base = "https://1.1.1.1"

  override protected def scmApp: HttpApp[IO] = HttpApp[IO] { req =>
    val expected = "Basic " + java.util.Base64.getEncoder.encodeToString("me@example.com:tok".getBytes("UTF-8"))
    val ok = req.headers.get(org.typelevel.ci.CIString("Authorization")).exists(_.head.value == expected)
    val path = req.uri.path.renderString
    def values(vs: List[Json], next: Option[String] = None) =
      IO.pure(Response[IO](Status.Ok).withEntity(Json.obj("values" -> vs.asJson, "next" -> next.asJson)))
    def commit(sha: String, msg: String, at: String) = Json.obj(
      "hash" -> sha.asJson,
      "message" -> msg.asJson,
      "date" -> at.asJson,
      "author" -> Json.obj("raw" -> "開発 太郎".asJson),
      "links" -> Json.obj("html" -> Json.obj("href" -> s"$base/team/app/commits/$sha".asJson))
    )
    if !ok then IO.pure(Response[IO](Status.Unauthorized))
    else
      path match {
        case "/2.0/repositories/team/app/commits" if req.uri.query.params.get("page").contains("2") =>
          values(List(commit("c3", s"${ScmBackfillSpec.key}-2 古い直し", "2024-01-05T00:00:00+00:00")))
        case "/2.0/repositories/team/app/commits" =>
          values(
            List(
              commit("c1", s"${ScmBackfillSpec.key}-1 ログインを直す", "2026-12-01T00:00:00+00:00"),
              commit("c2", "キーの無いコミット", "2026-11-01T00:00:00+00:00")
            ),
            Some(s"$base/2.0/repositories/team/app/commits?pagelen=100&page=2")
          )
        case "/2.0/repositories/team/app/pullrequests" =>
          values(List(Json.obj(
            "id" -> 5.asJson,
            "title" -> s"${ScmBackfillSpec.key}-2 画面".asJson,
            "description" -> "".asJson,
            "state" -> "MERGED".asJson,
            "updated_on" -> "2026-12-02T00:00:00+00:00".asJson,
            "links" -> Json.obj("html" -> Json.obj("href" -> s"$base/team/app/pull-requests/5".asJson)),
            "source" ->
              Json.obj("branch" -> Json.obj("name" -> "feature/x".asJson), "commit" -> Json.obj("hash" -> "c9".asJson))
          )))
        case "/2.0/repositories/team/app/refs/branches" =>
          values(List(Json.obj("name" -> s"feature/${ScmBackfillSpec.key.toLowerCase}-1-login".asJson)))
        case _ => IO.pure(Response[IO](Status.NotFound))
      }
  }

  private def detail(env: Env, at: String, id: UUID) =
    env.get(at, s"/api/tasks/$id").map(_._2.as[TaskDetailDto].toOption.get)

  /** 取り込みが終わるまで待って、結果を返す。 */
  private def waitDone(env: Env, at: String, pid: UUID, repoId: UUID): IO[RepoBackfillDto] = {
    def once = env.get(at, s"/api/projects/$pid/repos").map(_._2.as[List[RepoDto]].toOption.get.find(_.id ==
      repoId).flatMap(_.backfill))
    def go(n: Int): IO[RepoBackfillDto] = once.flatMap {
      case Some(b) if b.state != "running" => IO.pure(b)
      case _ if n <= 0 => IO.raiseError(new RuntimeException("終わりませんでした"))
      case _ => IO.sleep(200.millis) *> go(n - 1)
    }
    go(100)
  }

  withEnv("過去の分の取り込み: Basic 認証でページを送って読み、コミット・プルリクエスト・ブランチを紐付ける（いつ以降の指定も）") { env =>
    val pkey = ScmBackfillSpec.key
    for {
      a <- env.user("取り込み 三郎")
      (adm, at) = a
      _ <- env.users.update(adm.id, Some(true), None)
      p <- env.post(at, "/api/projects", CreateProjectReq(pkey, "過去の分", None).asJson)
      pid = p._2.hcursor.get[UUID]("id").toOption.get
      t1 <- env.post(at, s"/api/projects/$pid/tasks", CreateTaskReq("ログイン").asJson).map(_._2.as[TaskDto].toOption.get)
      t2 <- env.post(at, s"/api/projects/$pid/tasks", CreateTaskReq("画面").asJson).map(_._2.as[TaskDto].toOption.get)
      r <- env.post(
        at,
        s"/api/projects/$pid/repos",
        RepoReq("bitbucket", "team/app", base, Some(s"$base/2.0"), None, Some("me@example.com:tok"), None).asJson
      )
      repoId = r._2.hcursor.get[UUID]("id").toOption.get
      // 2025 年以降だけ: 古い c3 は読まない（ページを送る前に止まる）
      s1 <- env.post(at, s"/api/repos/$repoId/backfill", RepoBackfillReq(Some("2025-01-01")).asJson)
      _ = assertEquals(s1._1, Status.Accepted)
      b1 <- waitDone(env, at, pid, repoId)
      _ = assertEquals((b1.state, b1.repos, b1.commits, b1.pulls, b1.branches, b1.errors), ("done", 1, 1, 1, 1, Nil))
      d1 <- detail(env, at, t1.id)
      _ = assertEquals(d1.commits.map(_.sha), List("c1"))
      _ = assertEquals(d1.branches.map(_.name), List(s"feature/${pkey.toLowerCase}-1-login"))
      d2 <- detail(env, at, t2.id)
      _ = assertEquals(d2.pulls.map(p => (p.number, p.state)), List((5, "merged")))
      _ = assertEquals(d2.commits, Nil)
      // すべての期間: 2 ページ目の c3 も読む（すでに紐付けたものは数えない）
      _ <- env.post(at, s"/api/repos/$repoId/backfill", RepoBackfillReq(None).asJson)
      b2 <- waitDone(env, at, pid, repoId)
      _ = assertEquals((b2.state, b2.commits, b2.pulls, b2.branches), ("done", 1, 0, 0))
      _ <- detail(env, at, t2.id).map(d => assertEquals(d.commits.map(_.sha), List("c3")))
      // 日付が読めなければ始めない
      bad <- env.post(at, s"/api/repos/$repoId/backfill", RepoBackfillReq(Some("2025/01/01")).asJson)
      _ = assertEquals(bad._1, Status.BadRequest)
    } yield ()
  }

  withEnv("過去の分の取り込み: 「コミットのリンクにも使う」フィールドの値のキー（移行元の課題キー）でも紐付ける") { env =>
    val old = ScmBackfillSpec.key // 移行元のキー（このプロジェクトのキーとは別）
    for {
      a <- env.user("取り込み 四郎")
      (adm, at) = a
      _ <- env.users.update(adm.id, Some(true), None)
      p <- env.post(at, "/api/projects", CreateProjectReq(ScmBackfillSpec.key2, "移行先", None).asJson)
      pid = p._2.hcursor.get[UUID]("id").toOption.get
      jira <- env.post(
        at,
        s"/api/projects/$pid/fields",
        CustomFieldReq("JIRAキー", FieldKind.Text, Nil, required = false, scmKey = Some(true)).asJson
      ).map(_._2.as[CustomFieldDto].toOption.get)
      memo <-
        env.post(at, s"/api/projects/$pid/fields", CustomFieldReq("メモ", FieldKind.Text, Nil, required = false).asJson)
          .map(_._2.as[CustomFieldDto].toOption.get)
      _ = assert(jira.scmKey)
      _ = assert(!memo.scmKey)
      task = (t: String, f: UUID, v: String) =>
        env.post(at, s"/api/projects/$pid/tasks", CreateTaskReq(t, fields = Map(f.toString -> v.asJson)).asJson)
          .map(_._2.as[TaskDto].toOption.get)
      t1 <- task("ログイン", jira.id, s"$old-1")
      t10 <- task("前後の文字", jira.id, s"$old-10") // 「-1」で「-10」を拾わない
      t2 <- task("画面", memo.id, s"$old-2") // 使わないフィールドの値ではリンクしない
      r <- env.post(
        at,
        s"/api/projects/$pid/repos",
        RepoReq("bitbucket", "team/app", base, Some(s"$base/2.0"), None, Some("me@example.com:tok"), None).asJson
      )
      repoId = r._2.hcursor.get[UUID]("id").toOption.get
      _ <- env.post(at, s"/api/repos/$repoId/backfill", RepoBackfillReq(None).asJson)
      b <- waitDone(env, at, pid, repoId)
      _ = assertEquals((b.state, b.commits, b.pulls, b.branches), ("done", 1, 0, 1))
      d1 <- detail(env, at, t1.id)
      _ = assertEquals(d1.commits.map(_.sha), List("c1"))
      _ = assertEquals(d1.branches.map(_.name), List(s"feature/${old.toLowerCase}-1-login"))
      _ <- detail(env, at, t10.id).map(d => assertEquals((d.commits, d.branches), (Nil, Nil)))
      _ <- detail(env, at, t2.id).map(d => assertEquals((d.commits, d.pulls), (Nil, Nil)))
      // 値を変えれば次から新しいキーで紐付く（フィールドの設定を外せば紐付かない）
      _ <- env.put(
        at,
        s"/api/projects/$pid/fields/${memo.id}",
        CustomFieldReq("メモ", FieldKind.Text, Nil, required = false, scmKey = Some(true)).asJson
      )
      _ <- env.post(at, s"/api/repos/$repoId/backfill", RepoBackfillReq(None).asJson)
      b2 <- waitDone(env, at, pid, repoId)
      _ = assertEquals((b2.commits, b2.pulls), (1, 1))
      _ <- detail(env, at, t2.id).map(d =>
        assertEquals((d.commits.map(_.sha), d.pulls.map(_.number)), (List("c3"), List(5)))
      )
    } yield ()
  }
}

object ScmBackfillSpec {
  val key2: String = "M" + UUID.randomUUID().toString.filter(_.isLetter).toUpperCase.take(6)
  val key: String = "H" + UUID.randomUUID().toString.filter(_.isLetter).toUpperCase.take(6)
}
