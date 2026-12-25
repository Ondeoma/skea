package skea.api

import cats.effect.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.client.Client
import org.http4s.dsl.io.*
import org.http4s.implicits.*
import sbirds.auth.{IdpDirectory, OidcClient, OidcConfig, UserEvent}
import sbirds.http.{UserEventRoutes, UserReconciler}
import skea.shared.*
import doobie.implicits.*

import java.util.UUID

/**
 * IdP（sruru）で使えなくなった利用者を止める・戻す（IdpUserEvents・/auth/user-events・照らし合わせ）と、
 * ログインしたセッションに持つ項目（ID トークンそのものは持たない）。DB を使う（ApiDbSuite）。
 */
class IdpRevokeSpec extends ApiDbSuite {

  private def apiKey(env: Env, token: String): IO[String] =
    env.post(token, "/api/me/api-keys", CreateApiKeyReq("k", List("read"), None, None).asJson)
      .map(_._2.hcursor.get[String]("key").toOption.get)

  private def form(token: String) =
    Request[IO](Method.POST, uri"/auth/user-events").withEntity(UrlForm("user_update_token" -> token))

  withEnv("revoked でセッションが消え、API キーも断る。restored で API キーが戻り、管理者の disabled は残る") { env =>
    val h = new IdpUserEvents(env.users)
    for {
      a <- env.user("止める 一郎")
      (u, t) = a
      key <- apiKey(env, t)
      _ <- h.revoked(u.sub, "disabled")
      _ <- env.get(t, "/api/me").map(r => assertEquals(r._1, Status.Unauthorized, "画面のセッションは消える"))
      _ <- env.callKey(key, Method.GET, "/api/me").map(r => assertEquals(r._1, Status.Unauthorized, "API キーは断る"))
      _ <- env.sess.sessionFor(u.id).map(s => assertEquals(s, None, "通知・自動化の宛先にもしない"))
      // 何度呼ばれても同じ（止めた時刻は最初のまま）
      _ <- h.revoked(u.sub, "deleted")
      listed <- env.users.list(u.email, includeDisabled = true).map(_.find(_.id == u.id).get)
      _ = assert(listed.idpRevoked && !listed.disabled, "管理画面に IdP で停止中と出る（disabled とは別）")
      _ <- h.restored(u.sub)
      _ <- env.callKey(key, Method.GET, "/api/me").map(r => assertEquals(r._1, Status.Ok, "戻すと API キーはそのまま使える"))
      _ <- h.restored(u.sub)
      // 管理者が無効にした人は、IdP で戻しても無効のまま
      _ <- env.users.update(u.id, None, Some(true))
      _ <- h.revoked(u.sub, "disabled") *> h.restored(u.sub)
      _ <- env.callKey(key, Method.GET, "/api/me").map(r => assertEquals(r._1, Status.Unauthorized))
      d <- env.users.find(u.id)
      _ = assertEquals(d.map(_.disabled), Some(true))
      // 知らない sub は何もしない
      _ <- h.revoked("test:unknown-sub", "deleted") *> h.restored("test:unknown-sub")
    } yield ()
  }

  withEnv("IdP で止めた人は、メンション・担当者などの選ぶ候補に出ない（戻すと出る）") { env =>
    val h = new IdpUserEvents(env.users)
    val key = "I" + java.util.UUID.randomUUID().toString.filter(_.isLetterOrDigit).toUpperCase.take(8)
    for {
      a <- env.user("候補 管理")
      b <- env.user("候補 五郎")
      u = b._1
      pid <- env.projects.create(key, "候補", "", a._1.id).map(_.toOption.get)
      _ <- env.projects.setMember(pid, u.id, skea.core.Role.Edit)
      shown = (in: Boolean) =>
        for {
          found <- env.users.list(u.email, includeDisabled = false)
          aud <- env.projects.audience(pid)
          editors <- env.projects.usersWithRole(pid, "edit")
          meta <- env.projects.meta(pid, skea.core.Role.Admin)
          members <- env.projects.members(pid)
        } yield {
          assertEquals(found.exists(_.id == u.id), in, "ユーザーの候補")
          assertEquals(aud.exists(_.id == u.id), in, "メンションの候補")
          assertEquals(editors.contains(u.id), in, "役割での宛先")
          assertEquals(meta.get.members.exists(_.user.id == u.id), in, "担当者の候補")
          assert(members.exists(_.user.id == u.id), "メンバーの一覧の表示は変えない")
        }
      _ <- shown(true)
      _ <- h.revoked(u.sub, "disabled")
      _ <- shown(false)
      _ <- h.restored(u.sub)
      _ <- shown(true)
    } yield ()
  }

  withEnv("OIDC のログイン（upsert）で IdP で止めた印が外れる") { env =>
    val h = new IdpUserEvents(env.users)
    for {
      a <- env.user("戻る 二郎")
      (u, t) = a
      key <- apiKey(env, t)
      _ <- h.revoked(u.sub, "access_removed")
      _ <- env.callKey(key, Method.GET, "/api/me").map(r => assertEquals(r._1, Status.Unauthorized))
      _ <- env.users.upsert(u.sub, u.name, u.email, None)
      _ <- env.callKey(key, Method.GET, "/api/me").map(r => assertEquals(r._1, Status.Ok))
      listed <- env.users.list(u.email, includeDisabled = true).map(_.find(_.id == u.id).get)
      _ = assert(!listed.idpRevoked)
    } yield ()
  }

  withEnv("/auth/user-events: 偽の JWT は 401、本文が無ければ 400、確かめた知らせで止める・戻す") { env =>
    val h = new IdpUserEvents(env.users)
    val cfg = OidcConfig("http://idp.invalid", "skea", "secret", "http://localhost:8090/auth/callback")
    for {
      oidc <- OidcClient.create(cfg, Client.fromHttpApp(HttpApp.notFound[IO]))
      real = UserEventRoutes(oidc, h).orNotFound
      _ <- real.run(form("abc.def.ghi")).map(r => assertEquals(r.status, Status.Unauthorized))
      _ <- real.run(Request[IO](Method.POST, uri"/auth/user-events").withEntity(UrlForm()))
        .map(r => assertEquals(r.status, Status.BadRequest))
      a <- env.user("知らせ 三郎")
      (u, t) = a
      // 署名を確かめたあとの流れ（確かめる関数を差し替える）
      stub = (ev: UserEvent) => UserEventRoutes.of(_ => IO.pure(Right(ev)), h).orNotFound
      _ <- stub(UserEvent.Revoked(u.sub, "consent_revoked")).run(form("x")).map(r =>
        assertEquals(r.status, Status.NoContent)
      )
      _ <- env.get(t, "/api/me").map(r => assertEquals(r._1, Status.Unauthorized))
      _ <- stub(UserEvent.Updated(u.sub, Json.obj())).run(form("x")).map(r => assertEquals(r.status, Status.NoContent))
      t2 <- env.sess.issue(u).map(_.content)
      _ <- env.get(t2, "/api/me").map(r => assertEquals(r._1, Status.Ok))
    } yield ()
  }

  withEnv("1 日 1 回の照らし合わせ: revoked の人を止め、active で戻す（利用者の sub を問い合わせる）") { env =>
    val h = new IdpUserEvents(env.users)
    val cfg = OidcConfig("http://idp.invalid", "skea", "secret", "http://localhost:8090/auth/callback")
    def directory(answer: String => Json) = new IdpDirectory(
      Client.fromHttpApp(HttpRoutes.of[IO] {
        case req @ POST -> Root / "api" / "directory" / "status" =>
          req.as[Json].flatMap(j =>
            Ok(Json.obj("users" -> Json.fromValues(j.hcursor.get[List[String]]("subs").getOrElse(Nil).map(answer))))
          )
      }.orNotFound),
      Some(cfg)
    )
    for {
      a <- env.user("照合 四郎")
      (u, t) = a
      key <- apiKey(env, t)
      subs <- env.users.oidcSubs
      _ = assert(subs.contains(u.sub), "止めた人も含めて問い合わせる")
      revoke = directory(s =>
        if s == u.sub then Json.obj("sub" -> s.asJson, "status" -> "revoked".asJson, "reason" -> "deleted".asJson)
        else Json.obj("sub" -> s.asJson, "status" -> "unknown".asJson)
      )
      r1 <- new UserReconciler(revoke, IO.pure(List(u.sub)), h).runOnce
      _ = assertEquals(r1.revoked, 1)
      _ <- env.callKey(key, Method.GET, "/api/me").map(r => assertEquals(r._1, Status.Unauthorized))
      active = directory(s => Json.obj("sub" -> s.asJson, "status" -> "active".asJson))
      _ <- new UserReconciler(active, IO.pure(List(u.sub)), h).runOnce
      _ <- env.callKey(key, Method.GET, "/api/me").map(r => assertEquals(r._1, Status.Ok))
    } yield ()
  }

  /** 署名を確かめない読み取り用の JWT（ヘッダー・本文・偽の署名）。 */
  private def jwt(claims: Json): String = {
    val b64 = (s: String) => java.util.Base64.getUrlEncoder.withoutPadding.encodeToString(s.getBytes("UTF-8"))
    b64("""{"alg":"none"}""") + "." + b64(claims.noSpaces) + ".sig"
  }

  withEnv("セッションには ID トークンを持たず、要る項目だけを持つ。前の版が持った ID トークンからもアプリの一覧を読む") { env =>
    val claims = Json.obj(
      "iss" -> "https://idp.example".asJson,
      "aud" -> "skea".asJson,
      "sub" -> "oidc-claims".asJson,
      "email" -> "hanako@example.com".asJson,
      "nonce" -> "n".asJson,
      "sbirds_apps" -> Json.obj("stui" -> "チャット".asJson)
    )
    val xa = xaFixture()
    for {
      u <- env.users.upsert(s"test:${UUID.randomUUID()}", "項目 花子", None, None)
      res = sbirds.auth.LoginResult(sbirds.auth.Identity(u.sub, None, u.name, Nil), jwt(claims))
      t <- env.sess.issue(u, Some(res.sessionClaims)).map(_.content)
      hash = sbirds.auth.Crypto.sha256(t)
      s <- sql"select sso_claims from session where token_hash = $hash".query[Option[String]].unique.transact(xa)
      kept = s.flatMap(io.circe.parser.parse(_).toOption).flatMap(_.asObject).map(_.keys.toSet)
      _ = assertEquals(kept, Some(Set("iss", "aud", "sub", "sbirds_apps")))
      me <- env.get(t, "/api/me")
      n = me._2.hcursor.downField("appNames")
      _ = assertEquals(
        (n.get[String]("stui").toOption, n.get[String]("_sso:sub").toOption),
        (Some("チャット"), Some("oidc-claims"))
      )
      // 前の版（ID トークンそのもの）の値
      _ <- sql"update session set sso_claims = ${jwt(claims)} where token_hash = $hash".update.run.transact(xa)
      me2 <- env.get(t, "/api/me")
      _ = assertEquals(me2._2.hcursor.downField("appNames").get[String]("stui").toOption, Some("チャット"))
    } yield ()
  }

  withEnv("値の変更の知らせで、名前・メールアドレス・画像をログインを待たずに合わせる") { env =>
    env.user("名前を変える人").flatMap(a =>
      sbirds.testkit.IdpUpdatedCheck(xaFixture(), new IdpUserEvents(env.users), a._1.sub)
    )
  }
}
