package skea.db

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import doobie.postgres.circe.jsonb.implicits.*
import io.circe.Json
import sbirds.auth.SecretBox
import skea.shared.*

import java.time.Instant
import java.util.UUID

/** url・secret は開いた値（url は無ければ空. secret は開けなければ None）. */
final case class WebhookRow(id: UUID,
                            projectId: UUID,
                            name: String,
                            url: String,
                            secret: Option[String],
                            events: List[String],
                            enabled: Boolean,
                            kind: String,
                            ownerId: Option[UUID],
                            channelId: Option[String],
                            channelName: Option[String],
                            stuiHookId: Option[String])

/** kind が stui なら、ownerId の stui との連携で channelId に投稿する（url・secret は使わない）。stui_hook なら url（stui の受信 Webhook）に送る。 */
final case class DeliveryRow(id: UUID,
                             webhookId: UUID,
                             url: String,
                             secret: String,
                             event: String,
                             payload: Json,
                             attempts: Int,
                             kind: String = WebhookKind.Url,
                             ownerId: Option[UUID] = None,
                             channelId: Option[String] = None)

final case class RuleRow(id: UUID,
                         projectId: UUID,
                         name: String,
                         enabled: Boolean,
                         trigger: Json,
                         actions: Json,
                         runAs: Option[UUID],
                         createdBy: Option[UUID],
                         incomingToken: Option[String],
                         lastRunAt: Option[Instant],
                         createdAt: Instant,
                         scheduledRuns: Int = 0,
                         updatedBy: Option[UUID] = None) {

  /** 動かすユーザー: 実行ユーザーを指定していなければ、最後に中身を保存した人（古いルールは作った人）。 */
  def runner: Option[UUID] = runAs.orElse(updatedBy).orElse(createdBy)
}
final case class QueueRow(id: UUID,
                          ruleId: UUID,
                          taskId: Option[UUID],
                          actorId: Option[UUID],
                          event: Json,
                          depth: Int,
                          attempts: Int)

/** secret・token は開いた値（開けなければ None）. hasToken はトークンを保存しているか. projectId が空なら、全プロジェクト共通の接続. */
final case class RepoRow(id: UUID,
                         projectId: Option[UUID],
                         provider: String,
                         name: String,
                         webUrl: String,
                         apiUrl: Option[String],
                         secret: Option[String],
                         token: Option[String],
                         hasToken: Boolean,
                         branch: Option[String],
                         lastPolledAt: Option[Instant],
                         lastSha: Option[String],
                         allRepos: Boolean,
                         backfill: Option[Json] = None,
                         hookRegisteredAt: Option[Instant] = None,
                         hookError: Option[String] = None,
                         lastHookAt: Option[Instant] = None,
                         lastError: Option[String] = None,
                         lastErrorAt: Option[Instant] = None) {
  def shared: Boolean = projectId.isEmpty
}

/**
 * Webhook（送信）・自動化・SCM の設定と送信待ち。
 * 秘密の値（Webhook の URL と署名の秘密・リポジトリの署名の秘密とトークン・受信 Webhook のトークン）は box で暗号化して持つ
 * （文脈は `表.列:id`）。前の版の平文の列は、起動のときに SecretRewrap（skea.api.Secrets）で暗号化して空にする（それまでは平文の値を使う）。
 */
final class IntegrationStore(xa: Transactor[IO], box: SecretBox) extends TxStore(xa) {

  private def seal(table: String, column: String, id: UUID, v: String): String =
    box.encrypt(v, SecretBox.context(table, column, id))

  /** 暗号文を開く（無ければ前の版の平文の値. 開けなければ None）. */
  private def open(table: String,
                   column: String,
                   id: UUID,
                   enc: Option[String],
                   plain: Option[String]): Option[String] =
    box.reveal(enc, plain, SecretBox.context(table, column, id))

  // ---------------------------------------------------------------- Webhook

  private final case class HookRaw(id: UUID,
                                   projectId: UUID,
                                   name: String,
                                   urlEnc: Option[String],
                                   url: Option[String],
                                   secretEnc: Option[String],
                                   secret: Option[String],
                                   events: List[String],
                                   enabled: Boolean,
                                   kind: String,
                                   ownerId: Option[UUID],
                                   channelId: Option[String],
                                   channelName: Option[String],
                                   stuiHookId: Option[String]) {
    def row: WebhookRow = WebhookRow(
      id,
      projectId,
      name,
      open("webhook", "url_enc", id, urlEnc, url).getOrElse(""),
      open("webhook", "secret_enc", id, secretEnc, secret),
      events,
      enabled,
      kind,
      ownerId,
      channelId,
      channelName,
      stuiHookId
    )
  }

  private val hookCols =
    fr"""select id, project_id, name, url_enc, url, secret_enc, secret, events, enabled, kind, owner_id, channel_id, channel_name,
         stui_hook_id from webhook"""

  /** URL（空なら持たない）の暗号文. */
  private def hookUrl(id: UUID, url: String): Option[String] =
    Option(url).filter(_.nonEmpty).map(seal("webhook", "url_enc", id, _))

  def webhooks(projectId: UUID): IO[List[WebhookRow]] =
    tx((hookCols ++ fr"where project_id = $projectId order by name").query[HookRaw].to[List]).map(_.map(_.row))

  def webhook(id: UUID): IO[Option[WebhookRow]] =
    tx((hookCols ++ fr"where id = $id").query[HookRaw].option).map(_.map(_.row))

  /** owner は stui のチャンネルに投稿するときの、連携を使う人（保存した人）。hookId は stui に作った受信 Webhook の ID。 */
  def createWebhook(projectId: UUID,
                    r: WebhookReq,
                    secret: String,
                    owner: Option[UUID],
                    hookId: Option[String] = None): IO[UUID] = tx {
    val id = UUID.randomUUID()
    val kind = r.kind.getOrElse(WebhookKind.Url)
    sql"""insert into webhook (id, project_id, name, url_enc, secret_enc, events, enabled, kind, owner_id, channel_id, channel_name,
            stui_hook_id)
          values ($id, $projectId, ${r.name}, ${hookUrl(id, r.url)}, ${seal("webhook", "secret_enc", id, secret)},
                  ${r.events.toArray}, ${r.enabled}, $kind, $owner, ${r.channelId}, ${r.channelName}, $hookId)""".update.run.as(
      id
    )
  }

  def updateWebhook(id: UUID, r: WebhookReq, owner: Option[UUID], hookId: Option[String] = None): IO[Unit] = tx(
    sql"""update webhook set name = ${r.name}, url_enc = ${hookUrl(
        id,
        r.url
      )}, url = null, events = ${r.events.toArray},
          enabled = ${r.enabled}, kind = ${r.kind.getOrElse(
        WebhookKind.Url
      )}, owner_id = $owner, channel_id = ${r.channelId},
          channel_name = ${r.channelName}, stui_hook_id = $hookId where id = $id""".update.run.void
  )

  /** 署名の秘密を作り直す. */
  def resetWebhookSecret(id: UUID, secret: String): IO[Unit] = tx(
    sql"update webhook set secret_enc = ${seal("webhook", "secret_enc", id, secret)}, secret = null where id = $id".update.run.void
  )

  def deleteWebhook(id: UUID): IO[Unit] = tx(sql"delete from webhook where id = $id".update.run.void)

  /** イベントを、購読している有効な Webhook の送信待ちに積む。 */
  def enqueueDeliveries(projectId: UUID, event: String, payload: Json): IO[Int] = tx(
    sql"""insert into webhook_delivery (id, webhook_id, event, payload)
          select gen_random_uuid(), id, $event, $payload from webhook
          where project_id = $projectId and enabled and (cardinality(events) = 0 or $event = any(events))""".update.run
  )

  def deliveries(webhookId: UUID, limit: Int): IO[List[DeliveryDto]] = tx(
    sql"""select id, event, attempts, status_code, last_error, done_at, failed, created_at, payload from webhook_delivery
          where webhook_id = $webhookId order by created_at desc limit $limit""".query[DeliveryDto].to[List]
  )

  private final case class DeliveryRaw(id: UUID,
                                       webhookId: UUID,
                                       urlEnc: Option[String],
                                       url: Option[String],
                                       secretEnc: Option[String],
                                       secret: Option[String],
                                       event: String,
                                       payload: Json,
                                       attempts: Int,
                                       kind: String,
                                       ownerId: Option[UUID],
                                       channelId: Option[String]) {
    // 開けなければ空（WebhookService が送らずに失敗にする）
    def row: DeliveryRow = DeliveryRow(
      id,
      webhookId,
      open("webhook", "url_enc", webhookId, urlEnc, url).getOrElse(""),
      open("webhook", "secret_enc", webhookId, secretEnc, secret).getOrElse(""),
      event,
      payload,
      attempts,
      kind,
      ownerId,
      channelId
    )
  }

  def processDeliveries(batch: Int)(send: DeliveryRow => IO[(OutboxResult, Option[Int])]): IO[Int] =
    processEach(
      sql"""select d.id, d.webhook_id, w.url_enc, w.url, w.secret_enc, w.secret, d.event, d.payload, d.attempts, w.kind, w.owner_id,
              w.channel_id from webhook_delivery d join webhook w on w.id = d.webhook_id
            where d.done_at is null and not d.failed and d.not_before <= now() order by d.not_before limit $batch for update of d skip locked"""
        .query[DeliveryRaw].to[List].map(_.map(_.row))
    )(d => send(d).handleError(e => (OutboxResult.Retry(e.getMessage), None))) {
      case (d, (OutboxResult.Sent, code)) =>
        sql"update webhook_delivery set done_at = now(), attempts = attempts + 1, status_code = $code where id = ${d.id}".update.run
      case (d, (OutboxResult.Skip(r), code)) =>
        sql"update webhook_delivery set failed = true, last_error = $r, status_code = $code where id = ${d.id}".update.run
      case (d, (OutboxResult.Retry(err), code)) =>
        sql"""update webhook_delivery set attempts = attempts + 1, last_error = $err, status_code = $code, failed = ${d.attempts +
            1 >= 8},
              not_before = now() + make_interval(secs => ${Outbox.backoffSeconds(
            d.attempts
          )}) where id = ${d.id}""".update.run
    }

  def purgeDeliveries(days: Int): IO[Int] = tx(
    sql"delete from webhook_delivery where created_at < now() - make_interval(days => $days) and (done_at is not null or failed)".update.run
  )

  // ---------------------------------------------------------------- 自動化

  private final case class RuleRaw(id: UUID,
                                   projectId: UUID,
                                   name: String,
                                   enabled: Boolean,
                                   trigger: Json,
                                   actions: Json,
                                   runAs: Option[UUID],
                                   createdBy: Option[UUID],
                                   tokenEnc: Option[String],
                                   token: Option[String],
                                   lastRunAt: Option[Instant],
                                   createdAt: Instant,
                                   scheduledRuns: Int,
                                   updatedBy: Option[UUID]) {
    def row: RuleRow = RuleRow(
      id,
      projectId,
      name,
      enabled,
      trigger,
      actions,
      runAs,
      createdBy,
      open("automation_rule", "incoming_token_enc", id, tokenEnc, token),
      lastRunAt,
      createdAt,
      scheduledRuns,
      updatedBy
    )
  }

  private val ruleCols =
    fr"""select id, project_id, name, enabled, trigger, actions, run_as, created_by, incoming_token_enc, incoming_token, last_run_at,
         created_at, scheduled_runs, updated_by from automation_rule"""

  private def ruleList(where: Fragment): IO[List[RuleRow]] =
    tx((ruleCols ++ where).query[RuleRaw].to[List]).map(_.map(_.row))

  def rules(projectId: UUID): IO[List[RuleRow]] = ruleList(fr"where project_id = $projectId order by name")

  def rule(id: UUID): IO[Option[RuleRow]] = ruleList(fr"where id = $id").map(_.headOption)

  /** 受信 Webhook のトークンで引く（ハッシュで. 前の版の平文の列が残っていれば、それでも引く）. */
  def ruleByToken(token: String): IO[Option[RuleRow]] =
    ruleList(
      fr"where (incoming_token_hash = ${SecretBox.hash(token)} or incoming_token = $token) and enabled"
    )
      .map(_.headOption)

  /** トリガーの種類が type の有効なルール。 */
  def rulesFor(projectId: UUID, tpe: String): IO[List[RuleRow]] =
    ruleList(fr"where project_id = $projectId and enabled and trigger->>'type' = $tpe")

  def scheduledRules: IO[List[RuleRow]] = ruleList(fr"where enabled and trigger->>'type' = 'scheduled'")

  /** 受信 Webhook のトークンのハッシュと暗号文. */
  private def ruleToken(id: UUID, token: Option[String]): (Option[String], Option[String]) =
    (token.map(SecretBox.hash), token.map(seal("automation_rule", "incoming_token_enc", id, _)))

  def createRule(projectId: UUID, r: RuleReq, by: UUID, token: Option[String]): IO[UUID] = tx {
    val id = UUID.randomUUID()
    val (hash, enc) = ruleToken(id, token)
    sql"""insert into automation_rule (id, project_id, name, enabled, trigger, actions, run_as, created_by, updated_by,
            incoming_token_hash, incoming_token_enc)
          values ($id, $projectId, ${r.name}, ${r.enabled}, ${r.trigger}, ${r.actions}, ${r.runAs}, $by, $by, $hash, $enc)""".update.run
      .as(id)
  }

  /**
   * ルールを保存する。トリガー・アクションを変えたときは、保存した人（by）を最後に中身を保存した人にする。
   * 受信 Webhook のトークンは、まだ無いときだけ token にする（あれば使い続ける）。
   */
  def updateRule(id: UUID, r: RuleReq, by: UUID, token: Option[String]): IO[Unit] = tx {
    val (hash, enc) = ruleToken(id, token)
    val none = fr"incoming_token_hash is null and incoming_token is null"
    (fr"""update automation_rule set name = ${r.name}, enabled = ${r.enabled}, trigger = ${r.trigger}, actions = ${r.actions},
          run_as = ${r.runAs},
          incoming_token_hash = case when""" ++ none ++ fr"""then $hash else incoming_token_hash end,
          incoming_token_enc = case when""" ++ none ++ fr"""then $enc else incoming_token_enc end,
          updated_by = case when trigger is distinct from ${r.trigger} or actions is distinct from ${r.actions}
            then $by else updated_by end,
          scheduled_runs = case when trigger is distinct from ${r.trigger} then 0 else scheduled_runs end,
          updated_at = now() where id = $id""").update.run.void
  }

  def deleteRule(id: UUID): IO[Unit] = tx(sql"delete from automation_rule where id = $id".update.run.void)

  /** 前回の実行の時刻を記録する（定期トリガーなら動いた回数も数える）. */
  def touchRule(id: UUID, at: Instant, scheduled: Boolean = false): IO[Unit] =
    tx(sql"""update automation_rule set last_run_at = $at,
            scheduled_runs = scheduled_runs + ${if scheduled then 1 else 0} where id = $id""".update.run.void)

  def enqueueRun(ruleId: UUID, taskId: Option[UUID], actor: Option[UUID], event: Json, depth: Int): IO[Unit] = tx(
    sql"""insert into automation_queue (id, rule_id, task_id, actor_id, event, depth)
          values (${UUID.randomUUID()}, $ruleId, $taskId, $actor, $event, $depth)""".update.run.void
  )

  /** 実行待ちを1件ずつ取り出して run で処理する（SKIP LOCKED）。 */
  def processQueue(batch: Int)(run: QueueRow => IO[Unit]): IO[Int] =
    processEach(
      sql"""select id, rule_id, task_id, actor_id, event, depth, attempts from automation_queue
            where done_at is null and not_before <= now() order by created_at limit $batch for update skip locked""".query[
        QueueRow
      ].to[List]
    )(q => run(q).attempt) {
      case (q, Right(_)) =>
        sql"update automation_queue set done_at = now(), attempts = attempts + 1 where id = ${q.id}".update.run
      case (q, Left(_)) =>
        sql"""update automation_queue set attempts = attempts + 1, done_at = case when attempts + 1 >= 3 then now() else null end,
              not_before = now() + interval '1 minute' where id = ${q.id}""".update.run
    }

  def purgeQueue(days: Int): IO[Int] = tx(
    sql"delete from automation_queue where done_at < now() - make_interval(days => $days)".update.run *>
      sql"delete from automation_run where started_at < now() - make_interval(days => ${days * 3})".update.run
  )

  /** ルールの直前の実行の結果（失敗の通知を続けて出さないため）. */
  def lastRunStatus(ruleId: UUID): IO[Option[String]] =
    tx(sql"select status from automation_run where rule_id = $ruleId order by started_at desc limit 1".query[
      String
    ].option)

  def saveRun(ruleId: UUID, taskId: Option[UUID], status: String, log: Json, started: Instant): IO[Unit] = tx(
    sql"""insert into automation_run (id, rule_id, task_id, status, log, started_at, ended_at)
          values (${UUID.randomUUID()}, $ruleId, $taskId, $status, $log, $started, now())""".update.run.void
  )

  def runs(projectId: UUID, ruleId: Option[UUID], limit: Int): IO[List[RunDto]] = tx(
    (fr"""select r.id, r.rule_id, a.name, t.key, r.status, r.log, r.started_at, r.ended_at
          from automation_run r join automation_rule a on a.id = r.rule_id left join task t on t.id = r.task_id
          where a.project_id = $projectId""" ++ ruleId.fold(Fragment.empty)(id => fr"and r.rule_id = $id") ++
      fr"order by r.started_at desc limit $limit").query[RunDto].to[List]
  )

  // ---------------------------------------------------------------- SCM

  private final case class RepoRaw(id: UUID,
                                   projectId: Option[UUID],
                                   provider: String,
                                   name: String,
                                   webUrl: String,
                                   apiUrl: Option[String],
                                   secretEnc: Option[String],
                                   secret: Option[String],
                                   tokenEnc: Option[String],
                                   branch: Option[String],
                                   lastPolledAt: Option[Instant],
                                   lastSha: Option[String],
                                   allRepos: Boolean,
                                   backfill: Option[String],
                                   hookRegisteredAt: Option[Instant],
                                   hookError: Option[String],
                                   lastHookAt: Option[Instant],
                                   lastError: Option[String],
                                   lastErrorAt: Option[Instant]) {
    def row: RepoRow = RepoRow(
      id,
      projectId,
      provider,
      name,
      webUrl,
      apiUrl,
      open("scm_repo", "secret_enc", id, secretEnc, secret),
      tokenEnc.flatMap(e => box.decrypt(e, SecretBox.context("scm_repo", "token_enc", id))),
      tokenEnc.isDefined,
      branch,
      lastPolledAt,
      lastSha,
      allRepos,
      backfill.flatMap(io.circe.parser.parse(_).toOption),
      hookRegisteredAt,
      hookError,
      lastHookAt,
      lastError,
      lastErrorAt
    )
  }

  private val repoCols =
    fr"""select id, project_id, provider, name, web_url, api_url, secret_enc, secret, token_enc, branch, last_polled_at, last_sha,
         all_repos, backfill::text, hook_registered_at, hook_error, last_hook_at, last_error, last_error_at from scm_repo"""

  private def repoList(where: Fragment): IO[List[RepoRow]] =
    tx((repoCols ++ where).query[RepoRaw].to[List]).map(_.map(_.row))

  def repos(projectId: UUID): IO[List[RepoRow]] = repoList(fr"where project_id = $projectId order by name")

  def repo(id: UUID): IO[Option[RepoRow]] = repoList(fr"where id = $id").map(_.headOption)

  /** 全プロジェクト共通の接続. */
  def sharedRepos: IO[List[RepoRow]] = repoList(fr"where project_id is null order by provider, name")

  /** プロジェクトごとの連携のすべて（共通の接続と重なるかを見るため）. */
  def ownRepos: IO[List[RepoRow]] = repoList(fr"where project_id is not null order by name")

  /**
   * 定期の取り込みで、いま読むもの. Webhook が届いているもの（7 日以内）は、取りこぼしの備えだけなので 30 分ごとにする.
   * 相手の回数の上限に当たったものは next_poll_at まで待つ.
   */
  def pollableRepos: IO[List[RepoRow]] = repoList(
    fr"""where token_enc is not null and (next_poll_at is null or next_poll_at <= now())
         and not coalesce(last_hook_at > now() - interval '7 days' and last_polled_at > now() - interval '28 minutes', false)"""
  )

  /** 共通の接続にする（None）・プロジェクトの連携に戻す. */
  def setRepoProject(id: UUID, projectId: Option[UUID]): IO[Unit] =
    tx(sql"update scm_repo set project_id = $projectId where id = $id".update.run.void)

  /** secret は Webhook の署名の秘密、token はポーリングのアクセストークン（どちらも暗号化して持つ）. */
  def createRepo(projectId: Option[UUID], r: RepoReq, secret: String, token: Option[String]): IO[UUID] = tx {
    val id = UUID.randomUUID()
    sql"""insert into scm_repo (id, project_id, provider, name, web_url, api_url, secret_enc, token_enc, branch, all_repos)
          values ($id, $projectId, ${r.provider}, ${r.name}, ${r.webUrl}, ${r.apiUrl}, ${seal(
        "scm_repo",
        "secret_enc",
        id,
        secret
      )},
                  ${token.map(seal(
        "scm_repo",
        "token_enc",
        id,
        _
      ))}, ${r.branch}, ${r.allRepos.getOrElse(false)})""".update.run
      .as(id)
  }

  /** token が None のときはトークンを変えない。clearToken なら消す。トークンを変えたら、前の失敗は消して、すぐ次の回で読む。 */
  def updateRepo(id: UUID, r: RepoReq, token: Option[String], clearToken: Boolean): IO[Unit] = tx {
    val enc = token.map(seal("scm_repo", "token_enc", id, _))
    sql"""update scm_repo set provider = ${r.provider}, name = ${r.name}, web_url = ${r.webUrl}, api_url = ${r.apiUrl},
          branch = ${r.branch}, all_repos = ${r.allRepos.getOrElse(false)},
          token_enc = case when $clearToken then null else coalesce($enc, token_enc) end where id = $id""".update.run *>
      sql"""update scm_repo set last_error = null, last_error_at = null, last_error_auth = false, next_poll_at = null
            where id = $id""".update.run.void.whenA(clearToken || token.isDefined)
  }

  /** 署名の秘密を作り直す. */
  def resetRepoSecret(id: UUID, secret: String): IO[Unit] = tx(
    sql"update scm_repo set secret_enc = ${seal("scm_repo", "secret_enc", id, secret)}, secret = null where id = $id".update.run.void
  )

  def deleteRepo(id: UUID): IO[Unit] = tx(sql"delete from scm_repo where id = $id".update.run.void)

  /**
   * 過去の分の取り込みを始めた印を付ける. 動いているもの（2 時間以内に始めて終わっていない）があれば付けずに false.
   */
  def startBackfill(id: UUID, state: Json): IO[Boolean] = tx(
    sql"""update scm_repo set backfill = ${state.noSpaces}::jsonb where id = $id and not (
            coalesce(backfill->>'state', '') = 'running' and (backfill->>'startedAt')::timestamptz > now() - interval '2 hours')"""
      .update.run.map(_ > 0)
  )

  /** 過去の分の取り込みの進み具合・結果を書く. */
  def setBackfill(id: UUID, state: Json): IO[Unit] =
    tx(sql"update scm_repo set backfill = ${state.noSpaces}::jsonb where id = $id".update.run.void)

  /** Webhook を登録した（error が無ければ日時を記録し、あれば最後の失敗のわけだけを残す）. */
  def markHook(id: UUID, error: Option[String]): IO[Unit] = tx(
    sql"""update scm_repo set hook_error = $error,
          hook_registered_at = case when $error::text is null then now() else hook_registered_at end where id = $id""".update.run.void
  )

  /** Webhook が届いた（署名を確かめた後）. */
  def touchHook(id: UUID): IO[Unit] = tx(sql"update scm_repo set last_hook_at = now() where id = $id".update.run.void)

  def markPolled(id: UUID, lastSha: Option[String]): IO[Unit] = tx(
    sql"""update scm_repo set last_polled_at = now(), last_sha = coalesce($lastSha, last_sha), last_error = null,
          last_error_at = null, last_error_auth = false, next_poll_at = null where id = $id""".update.run.void
  )

  /** 定期の取り込みの失敗を残す. auth は認証・権限の失敗（待っても直らない）. next があれば、その時まで読まない（回数の上限）. */
  def markPollError(id: UUID, error: String, auth: Boolean = false, next: Option[Instant] = None): IO[Unit] = tx(
    sql"""update scm_repo set last_error = ${error.take(500)}, last_error_at = now(), last_error_auth = $auth,
          next_poll_at = $next
          where id = $id""".update.run.void
  )
}
