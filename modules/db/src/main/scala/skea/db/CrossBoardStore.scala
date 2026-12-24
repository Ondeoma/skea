package skea.db

import sbirds.db.*
import sbirds.shared.FractionalIndex

import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import skea.shared.*

import java.util.UUID

/**
 * プロジェクトをまたぐボード（/board）。並び順は task.global_rank（全員で共有する優先順位）で、未設定のものは下に並ぶ。
 * エージェントとして参加しているプロジェクトはバックログ（スプリントなし・計画中のスプリント）を除くタスク、"ユーザ"として参加しているプロジェクトは自分に見えるタスクだけを出す。
 */
final class CrossBoardStore(xa: Transactor[IO], tasks: TaskStore, help: HelpStore) extends TxStore(xa) {
  import CrossBoardStore.*

  /** ボードの行（タスク・プロジェクト・ステータス・並び順）。完了のものは doneDays 日以内に完了・更新したものだけ。 */
  def rows(agentPs: List[UUID], requesterPs: List[UUID], userId: UUID, doneDays: Int, limit: Int): IO[List[Row]] =
    if agentPs.isEmpty && requesterPs.isEmpty then IO.pure(Nil)
    else
      tx((fr"""select t.id, p.key, p.name, s.name, s.color, s.category, t.global_rank
               from task t join project p on p.id = t.project_id join status s on s.id = t.status_id
                 left join sprint sp on sp.id = t.sprint_id
               where t.deleted_at is null and not p.archived
                 and ((t.project_id = any(${agentPs.toArray}) and sp.state <> 'planned') or (t.project_id = any(${requesterPs.toArray}) and p.helpdesk and""" ++
        help.visibleTo(userId) ++
        fr"""))
                 and (s.category <> 'done' or coalesce(t.resolved_at, t.updated_at) > now() - make_interval(days => $doneDays))
               order by t.global_rank collate "C" nulls last, t.updated_at desc limit $limit""")
        .query[Row].to[List])

  /** プロジェクトとそのステータス（並びの順。アーカイブしたものは除く）。 */
  def projects(ids: List[UUID]): IO[List[CrossProjectDto]] =
    if ids.isEmpty then IO.pure(Nil)
    else
      tx(sql"""select p.key, p.name, s.name, s.category, s.color
               from project p join status s on s.project_id = p.id
               where p.id = any(${ids.toArray}) and not p.archived
               order by p.position collate "C", p.name, p.id, s.position""".query[(
        String,
        String,
        String,
        String,
        String
      )].to[List])
        .map(rs =>
          rs.groupBy(r => (r._1, r._2)).toList
            .sortBy((k, _) => rs.indexWhere(r => (r._1, r._2) == k))
            .map { case ((k, n), sts) => CrossProjectDto(k, n, sts.map(r => CrossStatusDto(r._3, r._4, r._5))) }
        )

  /** ボードのカード（TaskDto を付ける）。 */
  def cards(rows: List[Row]): IO[List[(Row, TaskDto)]] =
    tasks.dtos(rows.map(_.id)).map { ds =>
      val m = ds.map(d => d.id -> d).toMap
      rows.flatMap(r => m.get(r.id).map(r -> _))
    }

  /** タスクのプロジェクトと並び順（消したものは除く）。 */
  def ranks(ids: List[UUID]): IO[Map[UUID, (UUID, Option[String])]] = tx(
    sql"select id, project_id, global_rank from task where id = any(${ids.toArray}) and deleted_at is null"
      .query[(UUID, UUID, Option[String])].to[List]
  ).map(_.map((id, p, r) => id -> (p, r)).toMap)

  /** 並び順を書く（更新日時は変えない. 並べ替えはタスクの変更として扱わない）。 */
  def setRanks(ranks: List[(UUID, String)]): IO[Unit] =
    IO.whenA(ranks.nonEmpty)(tx(
      Update[(String, UUID)]("update task set global_rank = ? where id = ?").updateMany(ranks.map(_.swap)).void
    ))
}

object CrossBoardStore {

  final case class Row(id: UUID,
                       projectKey: String,
                       projectName: String,
                       statusName: String,
                       statusColor: String,
                       category: String,
                       rank: Option[String])

  /**
   * 動かしたカードに付ける並び順。ids は動かした後の列の並び（並べ替えてよいカードだけ）、ranks は今の値。
   * 前後のカードの値の間に入れられればそのカードだけを書き、入れられなければ（前後に値が無い・順が逆）列の全部を等間隔に振り直す。
   */
  def plan(ids: List[UUID], moved: UUID, ranks: Map[UUID, Option[String]]): List[(UUID, String)] = {
    val i = ids.indexOf(moved)
    if i < 0 then Nil
    else {
      val lo = ids.lift(i - 1).map(ranks.getOrElse(_, None))
      val hi = ids.lift(i + 1).map(ranks.getOrElse(_, None))
      val fits = (lo, hi) match {
        case (Some(None), _) | (_, Some(None)) => false
        case (Some(Some(a)), Some(Some(b))) => a < b
        case _ => true
      }
      if fits then List(moved -> FractionalIndex.between(lo.flatten, hi.flatten))
      else ids.zip(spread(ids.size))
    }
  }

  private val digits = (('0' to '9') ++ ('A' to 'Z') ++ ('a' to 'z')).mkString
  private val Width = 4
  private val Space = BigInt(digits.length).pow(Width)

  /** n 個の等間隔の値（4 桁. 末尾は 0 にしない）。 */
  def spread(n: Int): List[String] = (1 to n).toList.map { k =>
    val v = Space * k / (n + 1)
    val s = (0 until Width).foldLeft((v, "")) { case ((x, acc), _) =>
      (x / digits.length, digits((x % digits.length).toInt).toString + acc)
    }._2
    if s.endsWith("0") then s.dropRight(1) + "1" else s
  }
}
