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
                         hasSecret: Boolean = false) derives Encoder.AsObject, Decoder
final case class RepoReq(provider: String,
                         name: String,
                         webUrl: String,
                         apiUrl: Option[String],
                         branch: Option[String],
                         token: Option[String],
                         allRepos: Option[Boolean]) derives Encoder.AsObject, Decoder
