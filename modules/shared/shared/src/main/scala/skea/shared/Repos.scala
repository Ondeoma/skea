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
                         lastHookAt: Option[Timestamp] = None,
                         lastError: Option[String] = None,
                         lastErrorAt: Option[Timestamp] = None) derives Encoder.AsObject, Decoder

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

// ------------------------------------------------------------------ 全プロジェクト共通の接続

/** 共通の接続の使い方. on は使う（既定）、off は使わない、selected は選んだリポジトリ（repos. owner/repo の小文字）だけ. */
final case class ScmUsage(mode: String, repos: List[String] = Nil) derives Encoder.AsObject, Decoder {
  def allows(repo: String): Boolean = mode match {
    case ScmUsage.Off => false
    case ScmUsage.Selected => repos.contains(repo.trim.toLowerCase)
    case _ => true
  }
}

object ScmUsage {
  val On = "on"
  val Off = "off"
  val Selected = "selected"
  val default: ScmUsage = ScmUsage(On)

  /** 入力をそろえる（リポジトリは小文字にし、空と重複を除く. selected でなければ持たない）. 正しくなければ None. */
  def clean(u: ScmUsage): Option[ScmUsage] = {
    val repos = u.repos.map(_.trim.toLowerCase.stripPrefix("/").stripSuffix("/")).filter(_.nonEmpty).distinct
    u.mode match {
      case On | Off => Some(ScmUsage(u.mode))
      case Selected if repos.nonEmpty && repos.size <= 200 && repos.forall(r => r.length <= 200 && r.contains('/')) =>
        Some(ScmUsage(Selected, repos))
      case _ => None
    }
  }
}

/** 共通の接続で、カスタムフィールドの値から探してよい移行元のキー（NEW-123 の NEW）. プロジェクトごとにシステム管理者が登録する. */
final case class ScmKeys(keys: List[String]) derives Encoder.AsObject, Decoder

object ScmKeys {
  val Max = 100

  /** 書いた文字を分ける（空白〈全角も〉・読点・カンマ区切り）. */
  def split(text: String): List[String] = text.split("[\\s\u3000,、，]+").toList.filter(_.nonEmpty)

  /** 入力をそろえる（大文字にし、末尾の - と重複を除いて並べる）. 正しくなければ None. */
  def clean(k: ScmKeys): Option[ScmKeys] = {
    val keys = k.keys.map(_.trim.toUpperCase.stripSuffix("-")).filter(_.nonEmpty).distinct.sorted
    Option.when(keys.size <= Max && keys.forall(_.matches("[A-Z][A-Z0-9]{1,9}")))(ScmKeys(keys))
  }
}

/** プロジェクトの設定に出す、共通の接続（トークン・Webhook の URL・秘密の値は含めない）. */
final case class SharedRepoDto(provider: String,
                               name: String,
                               webUrl: String,
                               allRepos: Boolean,
                               lastPolledAt: Option[Timestamp],
                               lastHookAt: Option[Timestamp],
                               failing: Boolean) derives Encoder.AsObject, Decoder

/** keys は、共通の接続でフィールドの値から探す移行元のキー. */
final case class ProjectScmDto(usage: ScmUsage, shared: List[SharedRepoDto], keys: List[String])
  derives Encoder.AsObject, Decoder

/** 管理画面の、共通の接続と結び付いているタスク・プロジェクトの数. */
final case class AdminRepoDto(repo: RepoDto, tasks: Int, projects: Int) derives Encoder.AsObject, Decoder

/** 管理画面の、プロジェクトごとの使い方（メンバーでないものも）. ownRepos はそのプロジェクトだけの連携の数、visible は自分が開けるか. */
final case class AdminScmProjectDto(projectId: UUID,
                                    key: String,
                                    name: String,
                                    usage: ScmUsage,
                                    keys: List[String],
                                    ownRepos: Int,
                                    visible: Boolean)
  derives Encoder.AsObject, Decoder

final case class AdminScmDto(repos: List[AdminRepoDto], projects: List[AdminScmProjectDto]) derives Encoder.AsObject,
    Decoder

/**
 * 取得が止まっているリポジトリ連携（システム管理者の画面の帯）. projectKey が無ければ全プロジェクト共通の接続.
 * auth は、待っても直らない認証・権限の失敗（トークンの期限切れなど）か. lastPolledAt は最後に取得できた日時.
 */
final case class ScmAlertDto(id: UUID,
                             provider: String,
                             name: String,
                             allRepos: Boolean,
                             projectKey: Option[String],
                             reason: String,
                             auth: Boolean,
                             lastPolledAt: Option[Timestamp]) derives Encoder.AsObject, Decoder

final case class ProjectScmReq(projectId: UUID, usage: ScmUsage) derives Encoder.AsObject, Decoder

/** 共通の接続を、プロジェクトの連携に戻す先. */
final case class UnshareRepoReq(projectId: UUID) derives Encoder.AsObject, Decoder
