package skea.db

import sbirds.shared.FractionalIndex
import sbirds.db.*
import sbirds.shared.AppError

import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import doobie.postgres.circe.jsonb.implicits.*
import io.circe.Json
import io.circe.syntax.*
import skea.core.*
import skea.shared.*

import java.time.{Instant, LocalDate}
import java.util.UUID

/** プロジェクトと、その設定（メンバー・ステータス・ラベル・スプリント・カスタムフィールド）。 */
final class ProjectStore(xa: Transactor[IO]) extends TxStore(xa) {

  // ---------------------------------------------------------------- 共通

  /** プロジェクトの設定（ステータス・カスタムフィールド・スプリント）の並び順を ids の順にする。 */
  private def reorderC(table: String, projectId: UUID, ids: List[UUID]): ConnectionIO[Unit] =
    ids.zipWithIndex.traverse_((id, i) =>
      (fr"update" ++ Fragment.const(table) ++
        fr"set position = $i where id = $id and project_id = $projectId").update.run
    )

  /** 名前が一意の設定を更新する（名前の重複は Conflict、対象がなければ NotFound）。 */
  private def updateUniqueC(q: Fragment, what: String, name: String): ConnectionIO[Either[AppError, Unit]] =
    q.update.run.attemptSql.map {
      case Left(_) => Left(AppError(ErrorCode.NameTaken, s"$what「$name」はすでにあります"))
      case Right(0) => Left(AppError(ErrorCode.ItemNotFound, what))
      case Right(_) => Right(())
    }

  // ---------------------------------------------------------------- 権限

  /** 利用者のプロジェクトでの実効権限（APIキーのスコープ・対象プロジェクトも反映）。見えなければ None。 */
  def roleC(projectId: UUID, s: AuthSession): ConnectionIO[Option[Role]] =
    if !s.allowsProject(projectId) then none[Role].pure[ConnectionIO]
    else {
      val gids = s.groups.map(_.id).toArray
      for {
        exists <- sql"select exists(select 1 from project where id = $projectId)".query[Boolean].unique
        ur <- sql"select role from project_member where project_id = $projectId and user_id = ${s.user.id}".query[
          String
        ].option
        gr <- sql"select role from project_group_member where project_id = $projectId and group_id = any($gids)".query[
          String
        ].to[List]
      } yield
        if !exists then None
        else Access.effective(ur.flatMap(Role.parse), gr.flatMap(Role.parse)).map(Access.limit(s, _))
    }

  def role(projectId: UUID, s: AuthSession): IO[Option[Role]] = tx(roleC(projectId, s))

  /** 見えるプロジェクトの ID と権限（エージェントとして。ヘルプデスクの"ユーザ"として参加しているものは含めない）。 */
  def visibleC(s: AuthSession): ConnectionIO[Map[UUID, Role]] = membershipsC(s).map(_.filter(_._2.isAgent))

  def visible(s: AuthSession): IO[Map[UUID, Role]] = tx(visibleC(s))

  /** 参加しているプロジェクトの ID と権限（ヘルプデスクの"ユーザ"を含む）。 */
  def memberships(s: AuthSession): IO[Map[UUID, Role]] = tx(membershipsC(s))

  def membershipsC(s: AuthSession): ConnectionIO[Map[UUID, Role]] = {
    val gids = s.groups.map(_.id).toArray
    val q = sql"""select project_id, role from project_member where user_id = ${s.user.id}
                  union all select project_id, role from project_group_member where group_id = any($gids)"""
    q.query[(UUID, String)].to[List].map { rows =>
      rows.groupMapReduce(_._1)(r => Role.parse(r._2).getOrElse(Role.Requester))((a, b) => if a >= b then a else b)
        .filter((id, _) => s.allowsProject(id))
        .map((id, r) => id -> Access.limit(s, r))
    }
  }

  // ---------------------------------------------------------------- プロジェクト

  private val projCols =
    fr"""p.id, p.key, p.name, p.description, l.id, l.name, l.avatar_url, p.archived, p.created_at, p.helpdesk, p.helpdesk_manual_sprints, p.comment_fold,
         p.comment_edit, p.comment_delete
         from project p left join app_user l on l.id = p.lead_id"""

  private type ProjRow =
    (UUID, String, String, String, Option[UserBrief], Boolean, Instant, Boolean, Boolean, Int, Boolean, Boolean)

  private def projDto(r: ProjRow, role: Role): ProjectDto =
    ProjectDto(r._1, r._2, r._3, r._4, r._5, r._6, role.asString, r._7, r._8, r._9, r._10, r._11, r._12)

  def list(s: AuthSession, includeArchived: Boolean): IO[List[ProjectDto]] = tx {
    for {
      roles <- visibleC(s)
      rows <-
      (fr"select" ++ projCols ++ fr"where p.id = any(${roles.keys.toArray})" ++
        (if includeArchived then Fragment.empty else fr"and not p.archived") ++
        fr"""order by p.position collate "C", p.name""")
        .query[ProjRow].to[List]
    } yield rows.map(r => projDto(r, roles(r._1)))
  }

  /** すべてのプロジェクト（管理画面. メンバーでないものも、名前と人数だけ）。visible は s が見られるか。 */
  def adminList(s: AuthSession): IO[List[AdminProjectDto]] = tx(
    (
      visibleC(s),
      sql"""select p.id, p.key, p.name, l.id, l.name, l.avatar_url, p.archived, p.created_at, p.helpdesk,
              (select count(*)::int from project_member m where m.project_id = p.id),
              (select count(*)::int from project_group_member g where g.project_id = p.id),
              exists(select 1 from project_member m join app_user u on u.id = m.user_id
                     where m.project_id = p.id and m.role = 'admin' and not u.disabled and u.idp_revoked_at is null)
              or exists(select 1 from project_group_member g join group_member gm on gm.group_id = g.group_id
                          join app_user u on u.id = gm.user_id
                        where g.project_id = p.id and g.role = 'admin' and not u.disabled and u.idp_revoked_at is null)
            from project p left join app_user l on l.id = p.lead_id
            order by p.position collate "C", p.name"""
        .query[(UUID, String, String, Option[UserBrief], Boolean, Instant, Boolean, Int, Int, Boolean)].to[List]
    ).mapN((vis, rows) =>
      rows.map((id, key, name, lead, arch, at, help, people, groups, hasAdmin) =>
        AdminProjectDto(id, key, name, lead, arch, at, help, people, groups, hasAdmin, vis.contains(id))
      )
    )
  )

  def setArchived(id: UUID, on: Boolean): IO[Boolean] =
    tx(sql"update project set archived = $on where id = $id".update.run.map(_ > 0))

  def find(id: UUID): IO[Option[Project]] = tx(findC(id))

  def findC(id: UUID): ConnectionIO[Option[Project]] =
    sql"select id, key, name, description, lead_id, archived, created_at from project where id = $id".query[
      Project
    ].option

  def findByKey(key: String): IO[Option[Project]] = tx(
    sql"select id, key, name, description, lead_id, archived, created_at from project where key = ${key.trim.toUpperCase}".query[
      Project
    ].option
  )

  def dto(id: UUID, role: Role): IO[Option[ProjectDto]] = tx(dtoC(id, role))

  def dtoC(id: UUID, role: Role): ConnectionIO[Option[ProjectDto]] =
    (fr"select" ++ projCols ++ fr"where p.id = $id").query[ProjRow].option
      .map(_.map(projDto(_, role)))

  /** 作成者を管理者のメンバーにし、既定のステータス（作業前・進行中・待機中・完了）を作る。 */
  def create(key: String, name: String, description: String, creator: UUID): IO[Either[AppError, UUID]] = tx {
    sql"select exists(select 1 from project where key = $key)".query[Boolean].unique.flatMap { dup =>
      if dup then fail(AppError(ErrorCode.ProjectKeyTaken, s"プロジェクトキー $key は使われています"))
      else {
        val id = UUID.randomUUID()
        for {
          last <- sql"""select max(position collate "C") from project""".query[Option[String]].unique
          _ <- sql"""insert into project (id, key, name, description, lead_id, position)
                     values ($id, $key, $name, $description, $creator, ${FractionalIndex.after(last)})""".update.run
          _ <- sql"insert into project_member (project_id, user_id, role) values ($id, $creator, 'admin')".update.run
          _ <- List(
            ("作業前", StatusCategory.Todo, "#64748b"),
            ("進行中", StatusCategory.InProgress, "#2563eb"),
            ("待機中", StatusCategory.Waiting, "#d97706"),
            ("完了", StatusCategory.Done, "#16a34a")
          ).zipWithIndex.traverse_ { case ((n, c, col), i) =>
            sql"insert into status (id, project_id, name, category, color, position) values (${UUID.randomUUID()}, $id, $n, $c, $col, $i)".update.run
          }
        } yield Right(id)
      }
    }
  }

  /** コメントを畳む数の上限（大きすぎる値は畳まないのと同じなので、ここで止める）。 */
  val CommentFoldMax = 1000

  def update(id: UUID, r: UpdateProjectReq): IO[Unit] = tx {
    val sets = List(
      r.name.map(_.trim).filter(_.nonEmpty).map(v => fr"name = $v"),
      r.description.map(v => fr"description = $v"),
      r.leadId.map(v => fr"lead_id = $v"),
      r.archived.map(v => fr"archived = $v"),
      r.commentFold.map(v => fr"comment_fold = ${v.max(0).min(CommentFoldMax)}"),
      r.commentEdit.map(v => fr"comment_edit = $v"),
      r.commentDelete.map(v => fr"comment_delete = $v")
    ).flatten
    if sets.isEmpty then ().pure[ConnectionIO]
    else (fr"update project" ++ Sql.set(sets) ++ fr"where id = $id").update.run.void
  }

  /** 自分のコメントを編集・削除できるか（エージェントと"ユーザ"の設定）。 */
  def commentRules(id: UUID): IO[CommentRules] = tx(
    sql"""select comment_edit, comment_delete, help_requester_comment_edit, help_requester_comment_delete
          from project where id = $id""".query[CommentRules].unique
  )

  /** すべてのタスクを 1 つのアクティブスプリントに置くヘルプデスクか（スプリントの操作を止める）。 */
  def fixedSprint(id: UUID): IO[Boolean] =
    tx(sql"select exists(select 1 from project where id = $id and helpdesk and not helpdesk_manual_sprints)".query[
      Boolean
    ].unique)

  /** ヘルプデスクなら、ボードで完了したタスクを出す日数。ヘルプデスクでなければ None。 */
  def helpdeskDoneDays(id: UUID): IO[Option[Int]] =
    tx(sql"select done_hide_days from project where id = $id and helpdesk".query[Int].option)

  /** プロジェクトを消し（タスク・添付などは DB のカスケードで消える）、残った S3 のファイルのキーを返す。 */
  def delete(id: UUID): IO[List[String]] = tx(
    for {
      keys <- sql"""select a.s3_key from attachment a join task t on t.id = a.task_id where t.project_id = $id
                     union all select s3_key from pending_upload where project_id = $id""".query[String].to[List]
      _ <- sql"delete from project where id = $id".update.run
    } yield keys
  )

  def reorder(ids: List[UUID]): IO[Unit] = tx(
    ids.zipWithIndex.traverse_((id, i) => sql"update project set position = ${f"a$i%05d"} where id = $id".update.run)
  )

  // ---------------------------------------------------------------- メンバー

  def members(projectId: UUID): IO[List[MemberDto]] = tx(membersC(projectId))

  /** candidates なら、選ぶ候補にする人だけ（IdP で止めた人も除く）。メンバーの一覧の表示は、無効な人だけを除く。 */
  def membersC(projectId: UUID, candidates: Boolean = false): ConnectionIO[List[MemberDto]] =
    (fr"""select u.id, u.name, u.avatar_url, m.role from project_member m join app_user u on u.id = m.user_id
          where m.project_id = $projectId and""" ++ (if candidates then UserSql.usable("u") else fr"not u.disabled") ++
      fr"order by u.name")
      .query[(UUID, String, Option[String], String)].map((id, n, a, r) => MemberDto(UserBrief(id, n, a), r)).to[List]

  def setMember(projectId: UUID, userId: UUID, role: Role): IO[Unit] = tx(
    sql"""insert into project_member (project_id, user_id, role) values ($projectId, $userId, ${role.asString})
          on conflict (project_id, user_id) do update set role = excluded.role""".update.run.void
  )

  def removeMember(projectId: UUID, userId: UUID): IO[Unit] =
    tx(sql"delete from project_member where project_id = $projectId and user_id = $userId".update.run.void)

  def groupRoles(projectId: UUID): IO[List[GroupRoleDto]] = tx(
    sql"""select g.id, g.name, m.role from project_group_member m join user_group g on g.id = m.group_id
          where m.project_id = $projectId order by g.name""".query[GroupRoleDto].to[List]
  )

  def setGroupRole(projectId: UUID, groupId: UUID, role: Role): IO[Unit] = tx(
    sql"""insert into project_group_member (project_id, group_id, role) values ($projectId, $groupId, ${role.asString})
          on conflict (project_id, group_id) do update set role = excluded.role""".update.run.void
  )

  def removeGroupRole(projectId: UUID, groupId: UUID): IO[Unit] =
    tx(sql"delete from project_group_member where project_id = $projectId and group_id = $groupId".update.run.void)

  /** プロジェクトでの役割ごとの人（直接のメンバーと、グループで権限を持つ人）。role が "all" なら全員。 */
  def usersWithRole(projectId: UUID, role: String): IO[List[UUID]] = {
    val roles = role match {
      case "admin" => List("admin")
      case "edit" => List("edit", "admin")
      case _ => List("view", "edit", "admin")
    }
    tx(sql"""select m.user_id from project_member m join app_user u on u.id = m.user_id
             where m.project_id = $projectId and m.role = any(${roles.toArray}) and not u.disabled and u.idp_revoked_at is null
           union
           select gm.user_id from project_group_member pg join group_member gm on gm.group_id = pg.group_id join app_user u on u.id = gm.user_id
             where pg.project_id = $projectId and pg.role = any(${roles.toArray}) and not u.disabled
               and u.idp_revoked_at is null""".query[
      UUID
    ].to[List])
  }

  /** グループの人のうち、そのプロジェクトを閲覧できる人。 */
  def groupMembers(projectId: UUID, groupId: UUID): IO[List[UUID]] =
    (
      tx(sql"select gm.user_id from group_member gm where gm.group_id = $groupId".query[UUID].to[List]),
      audience(projectId)
    ).mapN {
      (gs, aud) =>
        val ids = aud.map(_.id).toSet; gs.filter(ids)
    }

  /** メンションの候補にするグループ（そのプロジェクトを閲覧できる人がいるもの. 数はその人だけ）と役割。 */
  def mentionGroups(projectId: UUID): IO[List[MentionGroupDto]] =
    (
      tx(audienceC(projectId).flatMap { a =>
        val ids = a.map(_.id).toArray
        sql"""select g.id, g.name, count(*)::int from user_group g join group_member gm on gm.group_id = g.id
              where gm.user_id = any($ids) group by g.id, g.name""".query[(UUID, String, Int)].to[List].map(a.size -> _)
      }),
      usersWithRole(projectId, "admin"),
      usersWithRole(projectId, "edit")
    ).mapN { case ((all, gs), adm, edt) =>
      List(
        MentionGroupDto("r:admin", "管理者", adm.size),
        MentionGroupDto("r:edit", "編集者", edt.size),
        MentionGroupDto("r:all", "全員", all)
      ).filter(_.count > 0) ++ gs.map((id, n, c) => MentionGroupDto(s"g:$id", n, c)).sortBy(_.name)
    }

  /**
   * メンションの候補で上に出す人（近い順. 重なりは除く）。タスクを渡すと、担当・そのタスクに最近コメントした人（新しい順）・
   * 報告者・ウォッチャー。続けて、プロジェクトで 30 日以内にコメントした人（新しい順. 30 人まで）。候補に出すかは audience で決まる。
   */
  def mentionNear(projectId: UUID, taskId: Option[UUID]): IO[List[UUID]] = tx(
    sql"""with t as (select id, assignee_id, reporter_id from task where id = $taskId and project_id = $projectId)
          select u from (
            select assignee_id as u, 0 as g, null::timestamptz as at from t
            union all
            select c.author_id, 1, max(c.created_at) from comment c join t on c.task_id = t.id
              where c.deleted_at is null group by c.author_id
            union all
            select reporter_id, 2, null from t
            union all
            select w.user_id, 3, null from task_watcher w join t on w.task_id = t.id
            union all
            (select c.author_id, 4, max(c.created_at) from comment c join task x on x.id = c.task_id
              where x.project_id = $projectId and c.deleted_at is null and c.created_at > now() - interval '30 days'
              group by c.author_id order by max(c.created_at) desc limit 30)
          ) z where u is not null order by g, at desc nulls last""".query[UUID].to[List]
  ).map(_.distinct)

  /** プロジェクトを閲覧できる有効なユーザー（メンションの候補・通知の宛先の確認）。ヘルプデスクの"ユーザ"は含めない。 */
  /** q を渡すと、名前かメールアドレスに q を含む人だけ（メンションの候補. メールアドレスは返さない）。 */
  def audience(projectId: UUID, q: Option[String] = None): IO[List[UserBrief]] =
    tx(audienceC(projectId, q = q))

  /** ヘルプデスクの"ユーザ"としてだけ参加している有効なユーザー（閲覧以上の人は含めない. 報告者・コメントの作成者の候補）。 */
  def requesters(projectId: UUID): IO[List[UserBrief]] = tx(
    (audienceC(projectId, withRequesters = true), audienceC(projectId)).mapN { (all, aud) =>
      val ids = aud.map(_.id).toSet; all.filterNot(u => ids(u.id))
    }
  )

  /**
   * コメントの作成者に指定できる人（ID・名前・メール）. プロジェクトのメンバー（"ユーザ"を含む）か、取り込みで作った
   * ログインできない利用者（ImportedPeople. 名前か ID）.
   */
  def commentAuthor(projectId: UUID, v: String): IO[Option[UUID]] = tx {
    val t = v.trim
    audienceC(projectId, withRequesters = true).flatMap { aud =>
      val ids = aud.map(_.id).toArray
      sql"""select id from app_user where (
              id = any($ids) and (id::text = $t or lower(name) = lower($t) or lower(coalesce(email, '')) = lower($t)))
              or (sub like ${ImportedPeople.Prefix + "%"} and (id::text = $t or name = $t))
            order by case when id = any($ids) then 0 else 1 end limit 1""".query[UUID].option
    }
  }

  /** withRequesters なら、ヘルプデスクの"ユーザ"も含める。 */
  def audienceC(projectId: UUID,
                withRequesters: Boolean = false,
                q: Option[String] = None): ConnectionIO[List[UserBrief]] = {
    val role = if withRequesters then fr"true" else fr"m.role <> 'requester'"
    val groupRole = if withRequesters then fr"true" else fr"pg.role <> 'requester'"
    (fr"""select distinct u.id, u.name, u.avatar_url from app_user u
          where not u.disabled and u.idp_revoked_at is null and (
            exists(select 1 from project_member m where m.project_id = $projectId and m.user_id = u.id and""" ++
      role ++
      fr""")
            or exists(select 1 from project_group_member pg join group_member gm on gm.group_id = pg.group_id
                      where pg.project_id = $projectId and gm.user_id = u.id and""" ++ groupRole ++ fr"""))""" ++
      UserSql.matching("u", q) ++ fr"order by u.name").query[UserBrief].to[List]
  }

  // ---------------------------------------------------------------- ステータス

  def statuses(projectId: UUID): IO[List[StatusDto]] = tx(statusesC(projectId))

  def statusesC(projectId: UUID): ConnectionIO[List[StatusDto]] =
    sql"select id, name, category, color, position from status where project_id = $projectId order by position, name".query[
      StatusDto
    ].to[List]

  def addStatus(projectId: UUID, r: StatusReq): IO[Either[AppError, StatusDto]] = tx {
    sql"select exists(select 1 from status where project_id = $projectId and name = ${r.name})".query[
      Boolean
    ].unique.flatMap { dup =>
      if dup then fail(AppError(ErrorCode.StatusNameTaken, s"ステータス「${r.name}」はすでにあります"))
      else
        sql"""insert into status (id, project_id, name, category, color, position)
              values (${UUID.randomUUID()}, $projectId, ${r.name}, ${r.category}, ${r.color.getOrElse("#64748b")},
                      coalesce((select max(position) + 1 from status where project_id = $projectId), 0))
              returning id, name, category, color, position""".query[StatusDto].unique.map(_.asRight[AppError])
    }
  }

  def updateStatus(projectId: UUID, id: UUID, r: StatusReq): IO[Either[AppError, Unit]] = tx(updateUniqueC(
    sql"update status set name = ${r.name}, category = ${r.category}, color = ${r.color.getOrElse("#64748b")} where id = $id and project_id = $projectId",
    "ステータス",
    r.name
  ))

  def reorderStatuses(projectId: UUID, ids: List[UUID]): IO[Unit] = tx(reorderC("status", projectId, ids))

  /** ステータスを削除する。使っているタスクは moveTo に移す。 */
  def deleteStatus(projectId: UUID, id: UUID, moveTo: UUID): IO[Either[AppError, Unit]] = tx {
    sql"select count(*) from status where project_id = $projectId and id in ($id, $moveTo)".query[Int].unique.flatMap {
      n =>
        if id == moveTo || n != 2 then fail(AppError(ErrorCode.StatusMoveToRequired))
        else
          for {
            _ <- sql"update task set status_id = $moveTo where status_id = $id".update.run
            _ <- sql"delete from status where id = $id".update.run
          } yield Right(())
    }
  }

  // ---------------------------------------------------------------- マイルストーン（ガントの目印）

  def createMilestone(projectId: UUID, name: String, date: LocalDate, color: String): IO[MilestoneDto] = tx {
    val id = UUID.randomUUID()
    sql"insert into milestone (id, project_id, name, date, color) values ($id, $projectId, $name, $date, $color)".update.run
      .as(MilestoneDto(id, name, date.toString, color))
  }

  def updateMilestone(projectId: UUID, id: UUID, name: String, date: LocalDate, color: String): IO[Boolean] =
    tx(sql"update milestone set name = $name, date = $date, color = $color where id = $id and project_id = $projectId".update.run.map(
      _ > 0
    ))

  def deleteMilestone(projectId: UUID, id: UUID): IO[Boolean] =
    tx(sql"delete from milestone where id = $id and project_id = $projectId".update.run.map(_ > 0))

  // ---------------------------------------------------------------- ラベル

  def labels(projectId: UUID): IO[List[LabelDto]] = tx(labelsC(projectId))

  def labelsC(projectId: UUID): ConnectionIO[List[LabelDto]] =
    sql"select id, name, color from label where project_id = $projectId order by name".query[LabelDto].to[List]

  /** 名前のラベルを返す（なければ作る）。 */
  def ensureLabelC(projectId: UUID, name: String, color: Option[String]): ConnectionIO[LabelDto] =
    sql"""insert into label (id, project_id, name, color) values (${UUID.randomUUID()}, $projectId, ${name.trim}, ${color.getOrElse(
        "#64748b"
      )})
          on conflict (project_id, name) do update set name = excluded.name returning id, name, color""".query[
      LabelDto
    ].unique

  def ensureLabel(projectId: UUID, name: String, color: Option[String]): IO[LabelDto] =
    tx(ensureLabelC(projectId, name, color))

  def updateLabel(projectId: UUID, id: UUID, r: LabelReq): IO[Either[AppError, Unit]] = tx(updateUniqueC(
    sql"update label set name = ${r.name.trim}, color = ${r.color.getOrElse("#64748b")} where id = $id and project_id = $projectId",
    "ラベル",
    r.name
  ))

  def deleteLabel(projectId: UUID, id: UUID): IO[Unit] =
    tx(sql"delete from label where id = $id and project_id = $projectId".update.run.void)

  // ---------------------------------------------------------------- カスタムフィールド

  def fields(projectId: UUID): IO[List[CustomFieldDto]] = tx(fieldsC(projectId))

  def fieldsC(projectId: UUID): ConnectionIO[List[CustomFieldDto]] =
    sql"""select id, name, kind, options, required, position, help_form, help_hint, scm_key from custom_field
          where project_id = $projectId order by position, name"""
      .query[(UUID, String, String, Json, Boolean, Int, Boolean, String, Boolean)]
      .map((id, n, k, o, r, p, hf, hh, sk) =>
        CustomFieldDto(id, n, k, o.as[List[String]].getOrElse(Nil), r, p, hf, hh, sk && FieldKind.isText(k))
      ).to[List]

  def addField(projectId: UUID, r: CustomFieldReq): IO[Either[AppError, CustomFieldDto]] = tx(
    sql"""insert into custom_field (id, project_id, name, kind, options, required, help_form, help_hint, scm_key, position)
          values (${UUID.randomUUID()}, $projectId, ${r.name.trim}, ${r.kind}, ${r.options.asJson}, ${r.required},
                  ${r.helpForm.getOrElse(false)}, ${r.helpHint.getOrElse("").trim}, ${r.scmKey.getOrElse(false)},
                  coalesce((select max(position) + 1 from custom_field where project_id = $projectId), 0))
          returning id""".query[UUID].unique.attemptSql.flatMap {
      case Left(_) => fail(AppError(ErrorCode.FieldNameTaken, s"フィールド「${r.name}」はすでにあります"))
      case Right(id) => fieldsC(projectId).map(_.find(_.id == id).toRight(AppError(ErrorCode.FieldNotFound)))
    }
  )

  def updateField(projectId: UUID, id: UUID, r: CustomFieldReq): IO[Either[AppError, Unit]] = tx(updateUniqueC(
    sql"""update custom_field set name = ${r.name.trim}, kind = ${r.kind}, options = ${r.options.asJson}, required = ${r.required},
          help_form = coalesce(${r.helpForm}, help_form), help_hint = coalesce(${r.helpHint.map(_.trim)}, help_hint),
          scm_key = coalesce(${r.scmKey}, scm_key)
          where id = $id and project_id = $projectId""",
    "フィールド",
    r.name
  ))

  def reorderFields(projectId: UUID, ids: List[UUID]): IO[Unit] = tx(reorderC("custom_field", projectId, ids))

  def deleteField(projectId: UUID, id: UUID): IO[Unit] =
    tx(sql"delete from custom_field where id = $id and project_id = $projectId".update.run.void)

  // ---------------------------------------------------------------- スプリント

  private val sprintCols =
    fr"id, project_id, name, goal, state, start_date::text, end_date::text, position, completed_at from sprint"

  def sprints(projectId: UUID, includeClosed: Boolean): IO[List[SprintDto]] = tx(sprintsC(projectId, includeClosed))

  def sprintsC(projectId: UUID, includeClosed: Boolean): ConnectionIO[List[SprintDto]] =
    (fr"select" ++ sprintCols ++ fr"where project_id = $projectId" ++
      (if includeClosed then Fragment.empty else fr"and state <> 'closed'") ++
      fr"order by case state when 'active' then 0 when 'planned' then 1 else 2 end, position, coalesce(completed_at, created_at) desc")
      .query[SprintDto].to[List]

  def sprint(id: UUID): IO[Option[SprintDto]] = tx(sprintC(id))

  def sprintC(id: UUID)
    : ConnectionIO[Option[SprintDto]] = (fr"select" ++ sprintCols ++ fr"where id = $id").query[SprintDto].option

  def activeSprintC(projectId: UUID): ConnectionIO[Option[SprintDto]] =
    (fr"select" ++ sprintCols ++ fr"where project_id = $projectId and state = 'active'").query[SprintDto].option

  def createSprint(projectId: UUID, r: SprintReq, start: Option[LocalDate], end: Option[LocalDate]): IO[SprintDto] = tx(
    sql"""insert into sprint (id, project_id, name, goal, start_date, end_date, position)
          values (${UUID.randomUUID()}, $projectId, ${r.name.trim}, ${r.goal.getOrElse("")}, $start, $end,
                  coalesce((select max(position) + 1 from sprint where project_id = $projectId), 0))
          returning id""".query[UUID].unique.flatMap(id => sprintC(id).map(_.get))
  )

  /** 完了済みのスプリントを作る（取り込みで、元のツールの終わったスプリントを残す）. 完了の日時は終わりの日（なければ今） */
  def createClosedSprint(projectId: UUID, name: String, start: Option[LocalDate], end: Option[LocalDate]): IO[UUID] =
    tx(
      sql"""insert into sprint (id, project_id, name, state, start_date, end_date, position, completed_at)
          values (${UUID.randomUUID()}, $projectId, ${name.trim}, 'closed', $start, $end,
                  coalesce((select max(position) + 1 from sprint where project_id = $projectId), 0),
                  coalesce(${end}::date::timestamptz, now()))
          returning id""".query[UUID].unique
    )

  def updateSprint(id: UUID, r: SprintReq, start: Option[LocalDate], end: Option[LocalDate]): IO[Unit] = tx(
    sql"update sprint set name = ${r.name.trim}, goal = ${r.goal.getOrElse("")}, start_date = $start, end_date = $end where id = $id".update.run.void
  )

  def startSprint(projectId: UUID, id: UUID, today: LocalDate): IO[Either[AppError, SprintDto]] = tx(
    activeSprintC(projectId).flatMap {
      case Some(a) => fail(AppError(ErrorCode.SprintAlreadyActive, s"スプリント「${a.name}」が進行中です。完了してから開始してください"))
      case None =>
        sql"""update sprint set state = 'active', start_date = coalesce(start_date, $today), end_date = coalesce(end_date, $today + 14)
              where id = $id and project_id = $projectId and state = 'planned'""".update.run.flatMap { n =>
          if n == 0 then fail(AppError(ErrorCode.SprintNotPlanned))
          else sprintC(id).map(_.toRight(AppError(ErrorCode.SprintNotFound)))
        }
    }
  )

  /** 完了したスプリントの未完了のタスクを moveTo（None ならバックログ）へ移す。移したタスクの数を返す。 */
  def completeSprint(projectId: UUID, id: UUID, moveTo: Option[UUID]): IO[Either[AppError, Int]] = tx(
    sql"update sprint set state = 'closed', completed_at = now() where id = $id and project_id = $projectId and state = 'active'".update.run.flatMap {
      n =>
        if n == 0 then fail(AppError(ErrorCode.SprintNotActive))
        else
          moveTo.filter(_ != id).traverse(m =>
            sql"select exists(select 1 from sprint where id = $m and project_id = $projectId and state <> 'closed')".query[
              Boolean
            ].unique
          ).flatMap {
            case Some(false) => fail[Int](AppError(ErrorCode.SprintMoveTargetNotFound))
            case _ =>
              sql"""update task t set sprint_id = $moveTo, updated_at = now() from status s
              where s.id = t.status_id and t.sprint_id = $id and s.category <> 'done' and t.deleted_at is null""".update.run.map(
                _.asRight
              )
          }
    }
  )

  def deleteSprint(projectId: UUID, id: UUID): IO[Either[AppError, Unit]] =
    tx(sql"delete from sprint where id = $id and project_id = $projectId and state <> 'active'".update.run.map(n =>
      if n == 0 then Left(AppError(ErrorCode.SprintActiveNotDeletable)) else Right(())
    ))

  def reorderSprints(projectId: UUID, ids: List[UUID]): IO[Unit] = tx(reorderC("sprint", projectId, ids))

  // ---------------------------------------------------------------- フォームの並び

  /** 作成フォームと窓口の新しい問い合わせの項目の並び（保存したまま. 足りない項目は FormLayout で補う）。 */
  def layout(projectId: UUID): IO[FormLayoutDto] = tx(layoutC(projectId))

  def layoutC(projectId: UUID): ConnectionIO[FormLayoutDto] =
    sql"select form_layout from project where id = $projectId".query[Json].option
      .map(_.flatMap(_.as[FormLayoutDto].toOption).getOrElse(FormLayoutDto()))

  def setLayout(projectId: UUID, l: FormLayoutDto): IO[Unit] =
    tx(sql"update project set form_layout = ${l.asJson} where id = $projectId".update.run).void

  // ---------------------------------------------------------------- まとめて取得

  def meta(projectId: UUID, role: Role): IO[Option[ProjectMetaDto]] = tx(
    dtoC(projectId, role).flatMap(_.traverse { p =>
      for {
        st <- statusesC(projectId)
        lb <- labelsC(projectId)
        sp <- sprintsC(projectId, includeClosed = false)
        fs <- fieldsC(projectId)
        ms <- membersC(projectId, candidates = true).map(_.filterNot(_.role == Roles.Requester)) // 担当者などの候補は、エージェントだけ
        ev <- sql"select coalesce(max(id), 0) from task_event where project_id = $projectId".query[Long].unique
        ly <- layoutC(projectId)
      } yield ProjectMetaDto(p, st, lb, sp, fs, ms, ev, ly)
    })
  )
}
