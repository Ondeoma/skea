package skea.integrations

import java.time.Instant

/** リポジトリのコミット（プロバイダによらない形）。repo はリポジトリの名前（owner/repo。分かる場合）。 */
final case class ScmCommit(sha: String,
                           message: String,
                           url: String,
                           author: String,
                           at: Instant,
                           branch: Option[String],
                           repo: Option[String] = None)

/** プルリクエスト（GitHub・spiwakawaka の pull_request、Bitbucket の pullrequest、GitLab の merge request）。state は open・closed・merged。 */
final case class ScmPull(repo: Option[String],
                         number: Int,
                         title: String,
                         body: String,
                         url: String,
                         state: String,
                         branch: Option[String],
                         headSha: Option[String],
                         updatedAt: Option[java.time.Instant] = None)

/** ブランチ（push・ブランチの作成・削除の Webhook から）。url はブランチを開く画面（分からなければ空）。deleted は消されたとき。 */
final case class ScmBranch(repo: Option[String], name: String, url: String, deleted: Boolean)

/** CI の実行の結果（workflow_run の形）。 */
final case class ScmRun(repo: Option[String], headSha: String, workflow: String, conclusion: String, url: String)

enum ScmProvider {
  case GitHub, GitLab, Bitbucket, Spiwakawaka
}

object ScmProvider {
  def parse(s: String): Option[ScmProvider] = s.trim.toLowerCase match {
    case "github" => Some(GitHub)
    case "gitlab" => Some(GitLab)
    case "bitbucket" => Some(Bitbucket)
    case "spiwakawaka" => Some(Spiwakawaka)
    case _ => None
  }
  extension (p: ScmProvider) {
    def asString: String = p match {
      case GitHub => "github"
      case GitLab => "gitlab"
      case Bitbucket => "bitbucket"
      case Spiwakawaka => "spiwakawaka"
    }
  }
}
