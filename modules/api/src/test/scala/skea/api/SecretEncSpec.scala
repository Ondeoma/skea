package skea.api

import cats.effect.IO
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import sbirds.auth.Crypto
import sbirds.db.JobLock
import sbirds.http.SecretRewrap
import skea.shared.*

import java.nio.charset.StandardCharsets.UTF_8
import java.security.{MessageDigest, SecureRandom}
import java.util.{Base64, UUID}
import javax.crypto.Cipher
import javax.crypto.spec.{GCMParameterSpec, SecretKeySpec}

/** 秘密の値を DB に暗号化して持つ（Webhook・リポジトリ・自動化の受信 Webhook・連携のトークン）. DB を使う（ApiDbSuite）。 */
class SecretEncSpec extends ApiDbSuite {

  /** 前の版の lib の形（v1: 鍵は SHA-256(salt + secret)、AAD なし）. */
  private def v1(plain: String): String = {
    val key = MessageDigest.getInstance("SHA-256").digest(("skea-secret-box:" + ApiDbSuite.TestSecret).getBytes(UTF_8))
    val iv = new Array[Byte](12)
    new SecureRandom().nextBytes(iv)
    val c = Cipher.getInstance("AES/GCM/NoPadding")
    c.init(Cipher.ENCRYPT_MODE, new SecretKeySpec(key, "AES"), new GCMParameterSpec(128, iv))
    "v1:" + Base64.getEncoder.encodeToString(iv ++ c.doFinal(plain.getBytes(UTF_8)))
  }

  private def project(env: Env, prefix: String) = {
    val pkey = prefix + UUID.randomUUID().toString.filter(_.isLetter).toUpperCase.take(6)
    for {
      a <- env.user(s"$prefix 管理者")
      (adm, at) = a
      _ <- env.users.update(adm.id, Some(true), None)
      p <- env.post(at, "/api/projects", CreateProjectReq(pkey, "秘密", None).asJson)
    } yield (adm, at, p._2.hcursor.get[UUID]("id").toOption.get)
  }

  withEnv("Webhook の署名の秘密は作ったとき・作り直したときだけ返し、DB には v2 の暗号文だけを持つ") { env =>
    val xa = xaFixture()
    val url = "https://203.0.113.10/hook"
    for {
      p <- project(env, "W")
      (_, at, pid) = p
      made <-
        env.post(at, s"/api/projects/$pid/webhooks", WebhookReq("受け口", url, Nil, true, Some(WebhookKind.Url)).asJson)
      _ = assertEquals(made._1, Status.Created, made.toString)
      w = made._2.as[WebhookDto].toOption.get
      secret = w.secret.get
      _ = assertEquals((w.url, w.hasSecret), (url, true))
      // 一覧では返さない（あることだけ）
      list <- env.get(at, s"/api/projects/$pid/webhooks").map(_._2.as[List[WebhookDto]].toOption.get)
      _ = assertEquals(list.map(x => (x.url, x.secret, x.hasSecret)), List((url, None, true)))
      // DB には平文が残らず、v2 の暗号文だけ
      raw <- sql"select url, secret, url_enc, secret_enc from webhook where id = ${w.id}"
        .query[(Option[String], Option[String], String, String)].unique.transact(xa)
      _ = assertEquals((raw._1, raw._2), (None, None))
      _ = assert(raw._3.startsWith(env.box.currentPrefix) && raw._4.startsWith(env.box.currentPrefix), raw.toString)
      _ = assert(!raw._3.contains(url) && !raw._4.contains(secret))
      row <- env.integ.webhook(w.id).map(_.get)
      _ = assertEquals((row.url, row.secret), (url, Some(secret)))
      // 作り直すと、新しい値をその応答でだけ返す
      reset <- env.post(at, s"/api/webhooks/${w.id}/secret", Json.obj())
      fresh = reset._2.as[WebhookDto].toOption.get.secret.get
      _ = assertNotEquals(fresh, secret)
      _ <- env.integ.webhook(w.id).map(r => assertEquals(r.flatMap(_.secret), Some(fresh)))
      // 別の列の暗号文を写しても開けない（文脈が違う）
      _ <- sql"update webhook set secret_enc = url_enc where id = ${w.id}".update.run.transact(xa)
      _ <- env.integ.webhook(w.id).map(r => assertEquals(r.flatMap(_.secret), None))
      gone <- env.get(at, s"/api/projects/$pid/webhooks").map(_._2.as[List[WebhookDto]].toOption.get)
      _ = assertEquals(gone.map(_.hasSecret), List(false))
    } yield ()
  }

  withEnv("リポジトリの署名の秘密は作ったときだけ返し、暗号化して持つ（署名はその値で確かめる）") { env =>
    val xa = xaFixture()
    for {
      p <- project(env, "R")
      (_, at, pid) = p
      made <- env.post(
        at,
        s"/api/projects/$pid/repos",
        RepoReq("spiwakawaka", "team/app", "https://git.example.com/team/app", None, None, Some("tok-123"), None).asJson
      )
      repo = made._2.as[RepoDto].toOption.get
      secret = repo.secret.get
      _ = assertEquals((repo.hasSecret, repo.hasToken), (true, true))
      list <- env.get(at, s"/api/projects/$pid/repos").map(_._2.as[List[RepoDto]].toOption.get)
      _ = assertEquals(list.map(r => (r.secret, r.hasSecret)), List((None, true)))
      raw <- sql"select secret, secret_enc, token_enc from scm_repo where id = ${repo.id}"
        .query[(Option[String], String, String)].unique.transact(xa)
      _ = assertEquals(raw._1, None)
      _ = assert(raw._2.startsWith(env.box.currentPrefix) && raw._3.startsWith(env.box.currentPrefix), raw.toString)
      row <- env.integ.repo(repo.id).map(_.get)
      _ = assertEquals((row.secret, row.token), (Some(secret), Some("tok-123")))
      // 署名を確かめる（ping は push ではないので 0 件）
      body = """{"zen":"ok"}"""
      ok <- env.send(
        Request[IO](Method.POST, Uri.unsafeFromString(s"/hooks/scm/${repo.id}")).withEntity(body).putHeaders(
          "X-Forgejo-Event" -> "ping",
          "X-Forgejo-Signature" -> Crypto.hmacHex(secret, body.getBytes(UTF_8))
        )
      )
      _ = assertEquals(ok._1, Status.Ok, ok.toString)
      bad <- env.send(
        Request[IO](Method.POST, Uri.unsafeFromString(s"/hooks/scm/${repo.id}")).withEntity(body).putHeaders(
          "X-Forgejo-Event" -> "ping",
          "X-Forgejo-Signature" -> Crypto.hmacHex("wrong", body.getBytes(UTF_8))
        )
      )
      _ = assertEquals(bad._1, Status.Unauthorized)
      reset <- env.post(at, s"/api/repos/${repo.id}/secret", Json.obj())
      _ = assert(reset._2.as[RepoDto].toOption.flatMap(_.secret).exists(_ != secret), reset.toString)
    } yield ()
  }

  withEnv("自動化の受信 Webhook のトークンはハッシュで引け、画面には受信 URL を表示し直せる") { env =>
    val xa = xaFixture()
    val actions = Json.arr(Json.obj("type" -> "create_task".asJson, "title" -> "受信".asJson))
    for {
      p <- project(env, "I")
      (_, at, pid) = p
      made <- env.post(
        at,
        s"/api/projects/$pid/automations",
        RuleReq("受信", true, Json.obj("type" -> "incoming_webhook".asJson), actions, None).asJson
      )
      rule = made._2.as[RuleDto].toOption.get
      token = rule.incomingUrl.get.split('/').last
      list <- env.get(at, s"/api/projects/$pid/automations").map(_._2.as[List[RuleDto]].toOption.get)
      _ = assertEquals(list.map(_.incomingUrl), List(rule.incomingUrl))
      raw <-
        sql"select incoming_token, incoming_token_hash, incoming_token_enc from automation_rule where id = ${rule.id}"
          .query[(Option[String], String, String)].unique.transact(xa)
      _ = assertEquals((raw._1, raw._2), (None, sbirds.auth.SecretBox.hash(token)))
      _ = assert(raw._3.startsWith(env.box.currentPrefix))
      hit <- env.send(Request[IO](Method.POST, Uri.unsafeFromString(s"/hooks/automation/$token")).withEntity("{}"))
      _ = assertEquals(hit._1, Status.Accepted, hit.toString)
      miss <- env.send(Request[IO](Method.POST, Uri.unsafeFromString(s"/hooks/automation/${token}x")).withEntity("{}"))
      _ = assertEquals(miss._1, Status.NotFound)
      // 保存し直しても、同じトークンを使い続ける
      _ <- env.put(at, s"/api/automations/${rule.id}", RuleReq("受信2", true, rule.trigger, actions, None).asJson)
      _ <- env.integ.rule(rule.id).map(r => assertEquals(r.flatMap(_.incomingToken), Some(token)))
    } yield ()
  }

  withEnv("前の版の平文の列・v1 の暗号文を、起動のときの書き直しで v2 にし、同じ値として使える") { env =>
    val xa = xaFixture()
    val (hookId, repoId, ruleId) = (UUID.randomUUID(), UUID.randomUUID(), UUID.randomUUID())
    val token = "in-" + UUID.randomUUID()
    for {
      p <- project(env, "M")
      (adm, _, pid) = p
      _ <- sql"""insert into webhook (id, project_id, name, url, secret, events, enabled, kind)
                 values ($hookId, $pid, '前', 'https://203.0.113.10/old', 'old-secret', '{}', true, 'url')""".update.run
        .transact(xa)
      _ <- sql"""insert into scm_repo (id, project_id, provider, name, web_url, secret, token_enc)
                 values ($repoId, $pid, 'github', 'team/old', 'https://git.example.com/team/old', 'repo-secret',
                         ${v1("old-token")})""".update.run.transact(xa)
      _ <- sql"""insert into automation_rule (id, project_id, name, trigger, actions, incoming_token)
                 values ($ruleId, $pid, '前', '{"type":"incoming_webhook"}'::jsonb, '[]'::jsonb, $token)""".update.run
        .transact(xa)
      _ <- sql"""insert into integration_token (user_id, provider, token_enc) values (${adm.id}, 'skiwi', ${v1(
          "link-token"
        )})
                 on conflict (user_id, provider) do update set token_enc = excluded.token_enc""".update.run.transact(xa)
      // 移す前も、平文・v1 の値を使える
      _ <- env.integ.ruleByToken(token).map(r => assertEquals(r.map(_.id), Some(ruleId)))
      _ <- env.integ.repo(repoId).map(r => assertEquals(r.flatMap(_.token), Some("old-token")))
      // 起動のときの処理（平文を暗号化してから、v1 を v2 に書き直す）
      _ <- Secrets.migrate(xa, new JobLock(xa, "test-secrets"), env.box)
      hook <- sql"select url, secret, url_enc, secret_enc from webhook where id = $hookId"
        .query[(Option[String], Option[String], String, String)].unique.transact(xa)
      _ = assertEquals((hook._1, hook._2), (None, None))
      _ = assert(hook._3.startsWith(env.box.currentPrefix) && hook._4.startsWith(env.box.currentPrefix))
      _ <- env.integ.webhook(hookId).map(w =>
        assertEquals(w.map(x => (x.url, x.secret)), Some(("https://203.0.113.10/old", Some("old-secret"))))
      )
      repo <- sql"select secret, secret_enc, token_enc from scm_repo where id = $repoId"
        .query[(Option[String], String, String)].unique.transact(xa)
      _ = assertEquals(repo._1, None)
      _ = assert(repo._2.startsWith(env.box.currentPrefix) && repo._3.startsWith(env.box.currentPrefix), repo.toString)
      _ <- env.integ.repo(repoId).map(r =>
        assertEquals(r.map(x => (x.secret, x.token)), Some((Some("repo-secret"), Some("old-token"))))
      )
      rule <- sql"select incoming_token, incoming_token_hash from automation_rule where id = $ruleId"
        .query[(Option[String], Option[String])].unique.transact(xa)
      _ = assertEquals(rule, (None, Some(sbirds.auth.SecretBox.hash(token))))
      _ <- env.integ.ruleByToken(token).map(r =>
        assertEquals(r.map(x => (x.id, x.incomingToken)), Some((ruleId, Some(token))))
      )
      link <- sql"select token_enc from integration_token where user_id = ${adm.id} and provider = 'skiwi'"
        .query[String].unique.transact(xa)
      _ = assert(link.startsWith(env.box.currentPrefix))
      _ = assertEquals(env.box.decrypt(link, sbirds.links.LinkClient.tokenContext(adm.id, "skiwi")), Some("link-token"))
      // 別の行の文脈では開けない
      _ = assertEquals(env.box.decrypt(link, sbirds.links.LinkClient.tokenContext(UUID.randomUUID(), "skiwi")), None)
      // もう一度動かしても変わらない
      again <- Secrets.plains.traverse(SecretRewrap.plain(xa, env.box, _))
      _ = assertEquals(again.map(_.done).sum, 0)
    } yield ()
  }
}
