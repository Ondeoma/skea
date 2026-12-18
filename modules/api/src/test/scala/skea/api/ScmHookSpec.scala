package skea.api

import cats.effect.IO
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.*
import skea.shared.*

import java.util.UUID
import java.util.concurrent.ConcurrentLinkedQueue
import scala.jdk.CollectionConverters.*

/**
 * リポジトリ連携の画面から、相手のサービスに Webhook を API で登録する（同じ URL があれば上書き. DB を使う（ApiDbSuite））.
 * 宛先の確かめ（NetGuard）で名前を引かないよう、URL は公開のアドレスの形にし、API は偽物で返す.
 */
class ScmHookSpec extends ApiDbSuite {

  private val base = "https://1.1.1.1"

  /** 届いた要求（メソッド・パス・本文）. */
  private val calls = new ConcurrentLinkedQueue[(String, String, Json)]()

  /** 偽の相手に登録されている Webhook（パスの頭 → URL と ID）. */
  private val existing = new java.util.concurrent.ConcurrentHashMap[String, (String, String)]()

  override protected def scmApp: HttpApp[IO] = HttpApp[IO] { req =>
    val path = req.uri.path.renderString
    req.as[String].flatMap { text =>
      val body = io.circe.parser.parse(text).getOrElse(Json.Null)
      calls.add((req.method.name, path, body))
      def ok(j: Json) = IO.pure(Response[IO](Status.Ok).withEntity(j))
      def hooksOf(root: String, bitbucket: Boolean) = {
        val hs = Option(existing.get(root)).toList.map((u, id) =>
          if bitbucket then Json.obj("uuid" -> id.asJson, "url" -> u.asJson)
          else Json.obj("id" -> id.toLong.asJson, "config" -> Json.obj("url" -> u.asJson), "url" -> u.asJson)
        ) :+ Json.obj("uuid" -> "{other}".asJson, "id" -> 1.asJson, "url" -> "https://example.com/other".asJson)
        if bitbucket then Json.obj("values" -> hs.asJson) else hs.asJson
      }
      def created(root: String, url: String, id: String) = IO(existing.put(root, (url, id))) *>
        ok(Json.obj("ok" -> true.asJson))
      (req.method, path) match {
        // Bitbucket のワークスペース
        case (Method.GET, "/2.0/workspaces/octava/hooks") => ok(hooksOf("bb", bitbucket = true))
        case (Method.POST, "/2.0/workspaces/octava/hooks") =>
          created("bb", body.hcursor.get[String]("url").getOrElse(""), "{abc}")
        case (Method.PUT, "/2.0/workspaces/octava/hooks/%7Babc%7D") => ok(Json.obj())
        // GitHub のリポジトリ（権限が無い）
        case (Method.GET, "/repos/team/app/hooks") =>
          IO.pure(Response[IO](Status.Forbidden).withEntity("""{"message":"Not Found"}"""))
        // spiwakawaka の配下のリポジトリ（b は権限が無い）
        case (Method.GET, "/api/repos") =>
          ok(Json.arr(Json.obj("fullName" -> "team/a".asJson), Json.obj("fullName" -> "team/b".asJson)))
        case (Method.GET, "/api/repos/team/a/hooks") => ok(Json.arr())
        case (Method.POST, "/api/repos/team/a/hooks") => ok(Json.obj())
        case (Method.GET, "/api/repos/team/b/hooks") => IO.pure(Response[IO](Status.Forbidden))
        case _ => IO.pure(Response[IO](Status.NotFound))
      }
    }
  }

  private def repo(env: Env, at: String, pid: UUID, id: UUID) =
    env.get(at, s"/api/projects/$pid/repos").map(_._2.as[List[RepoDto]].toOption.get.find(_.id == id).get)

  withEnv("Webhook の登録: 無ければ作り、同じ URL があれば上書き. 秘密の値を作り直すと合わせる. 権限が無ければわけを出す") { env =>
    for {
      a <- env.user("連携 四郎")
      (adm, at) = a
      _ <- env.users.update(adm.id, Some(true), None)
      key = "H" + UUID.randomUUID().toString.filter(_.isLetter).toUpperCase.take(6)
      p <- env.post(at, "/api/projects", CreateProjectReq(key, "Webhook", None).asJson)
      pid = p._2.hcursor.get[UUID]("id").toOption.get
      // Bitbucket のワークスペース（一括監視）
      r <- env.post(
        at,
        s"/api/projects/$pid/repos",
        RepoReq("bitbucket", "octava", base, Some(s"$base/2.0"), None, Some("me@example.com:tok"), Some(true)).asJson
      )
      bb = r._2.hcursor.get[UUID]("id").toOption.get
      secret = r._2.hcursor.get[String]("secret").toOption.get
      first <- env.post(at, s"/api/repos/$bb/hook", Json.obj())
      _ = assertEquals(first._1, Status.Ok, first._2.noSpaces)
      _ = assertEquals(first._2.hcursor.get[Int]("created").toOption, Some(1))
      post = calls.asScala.find(c => c._1 == "POST" && c._2 == "/2.0/workspaces/octava/hooks").get._3
      _ = assertEquals(post.hcursor.get[String]("url").toOption, Some(s"$publicUrl/hooks/scm/$bb"))
      _ = assertEquals(post.hcursor.get[String]("secret").toOption, Some(secret))
      _ = assert(post.hcursor.get[List[String]]("events").toOption.get.contains("pullrequest:fulfilled"), post)
      d1 <- repo(env, at, pid, bb)
      _ = assert(d1.hookRegisteredAt.isDefined && d1.hookError.isEmpty, d1)
      // 押し直すと上書き（作らない）
      again <- env.post(at, s"/api/repos/$bb/hook", Json.obj())
      _ = assertEquals(again._2.hcursor.get[Int]("updated").toOption, Some(1), again._2.noSpaces)
      // 秘密の値を作り直すと、新しい値で上書きする
      _ = calls.clear()
      sr <- env.post(at, s"/api/repos/$bb/secret", Json.obj())
      newSecret = sr._2.hcursor.get[String]("secret").toOption.get
      put = calls.asScala.find(_._1 == "PUT").map(_._3)
      _ = assertEquals(put.flatMap(_.hcursor.get[String]("secret").toOption), Some(newSecret))
      // GitHub のリポジトリ: 権限が無ければ、要る権限を案内する
      g <- env.post(
        at,
        s"/api/projects/$pid/repos",
        RepoReq("github", "team/app", s"$base/team/app", Some(base), None, Some("ghp_x"), None).asJson
      )
      gh = g._2.hcursor.get[UUID]("id").toOption.get
      ng <- env.post(at, s"/api/repos/$gh/hook", Json.obj())
      _ = assertEquals(ng._1, Status.BadRequest)
      _ = assert(ng._2.noSpaces.contains("admin:repo_hook"), ng._2.noSpaces)
      d2 <- repo(env, at, pid, gh)
      _ = assert(d2.hookRegisteredAt.isEmpty && d2.hookError.exists(_.contains("権限がありません")), d2)
      // spiwakawaka の一括監視: 配下のリポジトリごとに登録し、登録できなかったものを返す
      sw <- env.post(
        at,
        s"/api/projects/$pid/repos",
        RepoReq("spiwakawaka", "team", base, None, None, Some("t"), Some(true)).asJson
      )
      swId = sw._2.hcursor.get[UUID]("id").toOption.get
      part <- env.post(at, s"/api/repos/$swId/hook", Json.obj())
      _ = assertEquals(part._1, Status.Ok, part._2.noSpaces)
      _ = assertEquals(part._2.hcursor.get[Int]("created").toOption, Some(1))
      _ = assert(
        part._2.hcursor.get[List[String]]("failed").toOption.exists(f => f.size == 1 && f.head.startsWith("team/b")),
        part._2
      )
      // トークンが無ければ断る
      nt <- env.post(
        at,
        s"/api/projects/$pid/repos",
        RepoReq("github", "team/x", s"$base/team/x", None, None, None, None).asJson
      )
      none <- env.post(at, s"/api/repos/${nt._2.hcursor.get[UUID]("id").toOption.get}/hook", Json.obj())
      _ = assertEquals(none._1, Status.BadRequest)
    } yield ()
  }
}
