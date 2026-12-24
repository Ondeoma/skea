package skea.api

import cats.effect.*
import cats.syntax.all.*
import skea.core.*
import skea.db.*
import skea.shared.RepoReq

import java.net.URI
import java.util.UUID

/** 結び付ける先のタスクと、その今のプロジェクト（出来事はここに出す）. */
final case class ScmTarget(taskId: UUID, projectId: UUID)

/**
 * コミット・プルリクエスト・ブランチの文章から、結び付けるタスクを決める.
 * - プロジェクトの連携: そのプロジェクトのキー（SKEA-12）と、「コミットのリンクにも使う」カスタムフィールドの値のキー（移行元の Jira の課題キーなど）。
 * - 共通の接続: 全プロジェクトのキー. 見つからないキーだけ、フィールドの値で探す. ただし、そのキー（NEW-123 の NEW）を
 *   システム管理者が登録したプロジェクトだけ（プロジェクトの管理者がフィールドに書いただけでは、見られないリポジトリのものを引き寄せられない）。
 *   そのうえで、今のプロジェクトが共通の接続を使い、同じリポジトリを自分の連携で見ていないものだけにする.
 */
final class ScmTargets(integ: IntegrationStore, tasks: TaskStore, projects: ProjectStore, scm: ScmStore) {

  /** items は（リポジトリ名, 文章）. 同じ順で、それぞれの結び付ける先を返す. キーはまとめて 1 回で探す. */
  def resolve(r: RepoRow, items: List[(String, String)]): IO[List[List[ScmTarget]]] = {
    val keyed = items.map((repo, text) => repo -> TaskKeys.extract(text))
    val keys = keyed.flatMap(_._2).distinct
    if keys.isEmpty then IO.pure(items.map(_ => Nil))
    else
      for {
        found <- r.projectId.fold(anywhere(keys))(inProject(_, keys))
        pids <- tasks.projectsOf(found.values.flatten.toList.distinct)
        allows <- if r.shared then sharedScope(r) else IO.pure((_: UUID, _: String) => true)
      } yield keyed.map((repo, ks) =>
        ks.flatMap(found.getOrElse(_, Nil)).distinct
          .flatMap(t => pids.get(t).filter(allows(_, repo)).map(ScmTarget(t, _)))
      )
  }

  private def group(xs: List[(String, UUID)]): Map[String, List[UUID]] = xs.groupMap(_._1)(_._2)

  private def inProject(pid: UUID, keys: List[String]): IO[Map[String, List[UUID]]] =
    projects.find(pid).flatMap {
      case None => IO.pure(Map.empty)
      case Some(p) =>
        (tasks.idsByKeys(Some(p.id), keys.filter(_.startsWith(p.key + "-"))), tasks.idsByFieldKeys(p.id, keys))
          .mapN((own, byField) => group(own.toList ++ byField))
    }

  private def anywhere(keys: List[String]): IO[Map[String, List[UUID]]] =
    tasks.idsByKeys(None, keys).flatMap(own =>
      tasks.idsByRegisteredKeys(keys.filterNot(own.contains)).map(byField => group(own.toList ++ byField))
    )

  /** 共通の接続 r で、そのプロジェクトにそのリポジトリのものを結び付けてよいか. */
  private def sharedScope(r: RepoRow): IO[(UUID, String) => Boolean] =
    (scm.usages, integ.ownRepos).mapN { (usages, own) =>
      // 動いていない連携（トークンも Webhook も無い）には譲らない
      val rivals = own.filter(o => (o.hasToken || o.lastHookAt.isDefined) && ScmTargets.sameHost(o, r))
        .groupBy(_.projectId)
      (pid, repo) =>
        usages.get(pid).forall(_.allows(repo)) &&
          !rivals.getOrElse(Some(pid), Nil).exists(ScmTargets.covers(_, repo))
    }
}

object ScmTargets {

  private def host(u: String): String =
    scala.util.Try(Option(new URI(u.trim).getAuthority)).toOption.flatten.getOrElse("").toLowerCase

  /** 接続が見る範囲（サービス・ホスト・名前）. */
  private final case class Range(provider: String, host: String, name: String, all: Boolean) {
    def covers(repo: String): Boolean = if all then name.isEmpty || repo.startsWith(name + "/") else repo == name
  }
  private def norm(name: String): String = name.trim.toLowerCase.stripPrefix("/").stripSuffix("/")
  private def range(r: RepoRow): Range = Range(r.provider, host(r.webUrl), norm(r.name), r.allRepos)

  def sameHost(a: RepoRow, b: RepoRow): Boolean = a.provider == b.provider && host(a.webUrl) == host(b.webUrl)

  /** そのリポジトリ（owner/repo）を見る連携か. 一括監視は、名前（組織など）の配下のすべて（空ならどれでも）. */
  def covers(r: RepoRow, repo: String): Boolean = range(r).covers(norm(repo))

  /** 見る範囲が重なるか. */
  private def overlap(a: Range, b: Range): Boolean =
    a.provider == b.provider && a.host == b.host && (a.name == b.name || a.covers(b.name) || b.covers(a.name))

  def overlaps(a: RepoRow, b: RepoRow): Boolean = overlap(range(a), range(b))
  def overlaps(a: RepoRow, b: RepoReq): Boolean =
    overlap(range(a), Range(b.provider, host(b.webUrl), norm(b.name), b.allRepos.contains(true)))
}
