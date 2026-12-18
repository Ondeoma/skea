package skea.shared

import io.circe.*

import java.util.UUID

// ------------------------------------------------------------------ SCM

/** allRepos なら、サービス全体（組織・グループ・サーバー）の Webhook ですべてのリポジトリを監視する（name は組織名などの絞り込み. 空ならすべて）. */
/** secret（Webhook の署名の秘密）は、作ったときと作り直したときだけ返す（一覧では hasSecret だけ）. */
final case class RepoDto(id: UUID,
                         provider: String,
                         name: String,
                         webUrl: String,
                         apiUrl: Option[String],
                         branch: Option[String],
                         hookUrl: String,
                         secret: Option[String],
                         hasToken: Boolean,
                         lastPolledAt: Option[Timestamp],
                         allRepos: Boolean,
                         hasSecret: Boolean = false,
                         backfill: Option[RepoBackfillDto] = None,
                         hookRegisteredAt: Option[Timestamp] = None,
                         hookError: Option[String] = None,
                         lastHookAt: Option[Timestamp] = None) derives Encoder.AsObject, Decoder

/** 画面から Webhook を登録した結果（作った・上書きした数と、登録できなかった先. 一括監視の spiwakawaka はリポジトリごと）. */
final case class RepoHookDto(created: Int, updated: Int, failed: List[String], repo: RepoDto)
  derives Encoder.AsObject, Decoder

/**
 * 過去の分の取り込み（リポジトリの API で、コミット・プルリクエスト・ブランチを遡って読み、タスクキーで紐付ける）の進み具合と結果.
 * state は running・done・failed. 件数は新しく紐付けた数（repos は読んだリポジトリの数）. errors は読めなかったリポジトリなど（先頭の数件）.
 */
final case class RepoBackfillDto(state: String,
                                 startedAt: Timestamp,
                                 finishedAt: Option[Timestamp] = None,
                                 since: Option[String] = None,
                                 repos: Int = 0,
                                 commits: Int = 0,
                                 pulls: Int = 0,
                                 branches: Int = 0,
                                 errors: List[String] = Nil) derives Encoder.AsObject, Decoder

/** 過去の分の取り込みの指定. since（YYYY-MM-DD）以降のもの. 無ければすべて（上限まで）. */
final case class RepoBackfillReq(since: Option[String] = None) derives Encoder.AsObject, Decoder
final case class RepoReq(provider: String,
                         name: String,
                         webUrl: String,
                         apiUrl: Option[String],
                         branch: Option[String],
                         token: Option[String],
                         allRepos: Option[Boolean]) derives Encoder.AsObject, Decoder
