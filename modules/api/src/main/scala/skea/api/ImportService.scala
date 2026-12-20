package skea.api

import sbirds.shared.AppError

import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import org.http4s.Uri
import skea.core.*
import skea.db.*
import skea.shared.*

import java.time.{Instant, LocalDate, LocalDateTime, OffsetDateTime, ZoneId}
import java.time.format.DateTimeFormatter
import java.util.{Locale, UUID}

/**
 * CSV・Jira からの取り込み（名前でステータス・担当者・ラベル・スプリントを探す。親子は ref でつなぐ）。
 * 説明の中の元の課題へのリンクは、取り込んだタスクへのリンクに差し替え、課題どうしのリンクも張る。
 * 前に取り込んだタスクの説明にある、今回取り込んだ課題へのリンクも差し替える（元の課題キーは task.import_ref に残す）。
 * コメントは元の日時で、通知を出さずに作る（作成者がメンバーにいなければ、取り込んだ人の名前で作り、本文の先頭に元の作成者を書く）。
 * 元の課題キーは、指定があればカスタムフィールドにも残す。作成・更新・解決の日時は元の日時にする。
 * 添付ファイルは、Jira の認証があれば Jira から取って、元の日時で付ける（JiraFetch）。説明・コメントの添付の画像・リンクは、
 * 付いている添付への埋め込みにする（取り込み直しで添付をあとから付けたときも. 前に取り込んだ分は embed で直す）。
 * コメント・添付は内部（ヘルプデスクの"ユーザ"に見せない）にもできる。カスタムフィールドと共有先（通知は出さない）も入れる。
 * すでに取り込んだ課題（同じ元の課題キー）の行は、タスクを作り直さず、まだないコメント（同じ日時・本文）と添付（同じ名前・日時）だけを足す。
 */
final class ImportService(projects: ProjectStore,
                          users: UserStore,
                          tasks: TaskStore,
                          svc: TaskService,
                          files: Attachments,
                          fetch: JiraFetch,
                          help: HelpStore,
                          cfg: ApiConfig) {

  private val jiraDate =
    List("d/MMM/yy h:mm a", "d/MMM/yy H:mm", "d/MMM/yy", "yyyy/MM/dd", "yyyy-MM-dd", "M/d/yyyy", "yyyy年M月d日")
      .map(p => DateTimeFormatter.ofPattern(p, Locale.ENGLISH)) ++ ImportService.jiraJa

  /**
   * 元の課題キーを残すカスタムフィールド（名前で探し、なければ作る. 取り込みはプロジェクトの管理者だけが行う）。
   * 確認（dryRun）では作らない。
   */
  private def keyField(projectId: UUID, name: Option[String], dryRun: Boolean): Res[Option[UUID]] =
    name.map(_.trim).filter(_.nonEmpty) match {
      case None => IO.pure(Right(None))
      case Some(n) => projects.fields(projectId).flatMap(_.find(_.name == n) match {
          case Some(f) if f.kind == FieldKind.Text || f.kind == FieldKind.Textarea => IO.pure(Right(Some(f.id)))
          case Some(_) => IO.pure(Left(AppError(ErrorCode.ImportKeyFieldKind)))
          case None if dryRun => IO.pure(Right(None))
          case None =>
            projects.addField(projectId, CustomFieldReq(n.take(100), FieldKind.Text, Nil, required = false)).map(
              _.map(f => Some(f.id))
            )
        })
    }

  /** 日付（2026-11-15、2026/11/15、Jira の 15/Nov/26 10:00 AM・30/11/26 10:00 午後 など。時刻は捨てる）。 */
  def date(s: String): Option[LocalDate] = {
    val t = s.trim
    if t.isEmpty then None
    else
      scala.util.Try(LocalDate.parse(t.take(10))).toOption.orElse(
        jiraDate.iterator.flatMap(f =>
          scala.util.Try(LocalDate.parse(t, f)).toOption.orElse(
            scala.util.Try(java.time.LocalDateTime.parse(t, f).toLocalDate).toOption
          )
        ).nextOption()
      ).orElse(
        // 時刻つきの書式は、日付の部分だけで読む
        jiraDate.iterator.flatMap(f => scala.util.Try(LocalDate.parse(t.takeWhile(_ != ' '), f)).toOption).nextOption()
      )
  }

  /** ステータスの名前を、同じ名前か、名前から推した区分のステータスにする。 */
  private def statusFor(sts: List[StatusDto], name: String): (Option[UUID], Option[String]) = {
    val n = name.trim.toLowerCase
    sts.find(_.name.toLowerCase == n) match {
      case Some(st) => (Some(st.id), None)
      case None if n.isEmpty => (None, None)
      case None =>
        val cat =
          if "完了|終了|done|closed|resolved|fixed|クローズ".r.findFirstIn(n).isDefined then StatusCategory.Done
          else if "待|wait|block|hold|保留|pending".r.findFirstIn(n).isDefined then StatusCategory.Waiting
          else if "進行|対応中|作業中|progress|doing|review|レビュー|開発中".r.findFirstIn(n).isDefined then StatusCategory.InProgress
          else StatusCategory.Todo
        (
          sts.find(_.category == cat).map(_.id),
          Some(s"ステータス「$name」がないため「${sts.find(_.category == cat).map(_.name).getOrElse("")}」にしました")
        )
    }
  }

  /** 元の課題キー（key がなければ、ref が課題キーの形ならそれ）。 */
  private def keyOf(r: ImportRow): Option[String] =
    r.key.map(_.trim).filter(_.nonEmpty).orElse(r.ref.map(_.trim).flatMap(ImportLinks.keyOf))

  def run(op: Op, projectId: UUID, req: ImportReq): Res[ImportResultDto] =
    if req.rows.size > 2000 then IO.pure(Left(AppError(ErrorCode.TemplateImportTooMany)))
    else if req.rows.map(_.comments.size).sum > ImportService.MaxComments ||
      req.rows.map(_.attachments.size).sum > ImportService.MaxAttachments
    then IO.pure(Left(AppError(ErrorCode.ImportTooLarge)))
    else
      req.jira.traverse(j => fetch.site(j).map(j -> _)) match {
        case Left(e) => IO.pure(Left(e))
        case Right(jira) => keyField(projectId, req.keyField, req.dryRun).flatMap {
            case Left(f) => IO.pure(Left(f))
            case Right(kf) => (if req.dryRun then IO.unit else closedSprints(projectId, req)) *>
                runWith(op, projectId, req, kf, jira)
          }
      }

  /** 取り込む行のスプリントのうち、プロジェクトにない名前（完了済みのものも探す）. */
  private def missingSprints(req: ImportReq, sprints: List[SprintDto]): List[String] =
    req.rows.flatMap(_.sprint.map(_.trim).filter(_.nonEmpty)).distinct.filterNot(n => sprints.exists(_.name == n))

  /**
   * ないスプリントを、完了済みのスプリントとして作る（元のツールの過去のスプリントを残す）.
   * 期間は、そのスプリントのタスクの作成日の最初から、解決日（なければ更新日）の最後まで.
   */
  private def closedSprints(projectId: UUID, req: ImportReq): IO[Unit] = {
    val zone = Op.zone(cfg.timezone)
    projects.sprints(projectId, includeClosed = true).flatMap { sprints =>
      missingSprints(req, sprints).traverse_ { n =>
        val rows = req.rows.filter(_.sprint.exists(_.trim == n))
        def days(f: ImportRow => Option[String]) =
          rows.flatMap(r => f(r).flatMap(ImportService.dateTime(_, zone))).map(_.atZone(zone).toLocalDate)
        val start = days(_.created).minOption
        val end = days(r => r.resolved.orElse(r.updated)).maxOption.filter(e => start.forall(!e.isBefore(_)))
        projects.createClosedSprint(projectId, n, start, end)
      }
    }
  }

  /** 説明・コメントの本文（Jira の書き出しなら Jira の記法、ほかは Markdown 風）. */
  private def toDoc(req: ImportReq, text: String): Json =
    if req.jiraMarkup then JiraWiki.toDoc(text) else RichText.fromMarkdown(text)

  /** 先頭に斜体の 1 行（元のコメントの作成者など）を足す. */
  private def withHead(head: Option[String], doc: Json): Json = head.fold(doc) { h =>
    val p = Json.obj(
      "type" -> Json.fromString("paragraph"),
      "content" -> Json.arr(Json.obj(
        "type" -> Json.fromString("text"),
        "text" -> Json.fromString(h),
        "marks" -> Json.arr(Json.obj("type" -> Json.fromString("italic")))
      ))
    )
    doc.mapObject(o => o.add("content", Json.fromValues(p :: o("content").flatMap(_.asArray).toList.flatten)))
  }

  /**
   * 取り込んだタスク（only. None ならプロジェクトのすべて）の説明・コメントの添付ファイルの画像・リンク
   * （jira-attachment:名前、前の取り込みで「📎 名前」の文字にしたもの）を、そのタスクに付いている添付への埋め込みにする
   * （同じ名前の添付が複数あれば ImportService.pickAttachment で選ぶ. 見つからないものは「📎 名前」にして、あとで埋め込めるようにする）.
   * 埋め込んだ数と、書き換えた説明・コメントの数を返す.
   */
  private def embedAttachments(projectId: UUID, only: Option[Set[UUID]]): IO[(Int, Int)] =
    if only.exists(_.isEmpty) then IO.pure((0, 0))
    else
      (tasks.importedAttachments(projectId, only), tasks.importRefs(projectId)).flatMapN { (rows, refs) =>
        // タスクのキー → 元の課題キー（名前の中の課題キーをタスクへのリンクにしてしまったものを戻す）
        val original = refs.map((ref, v) => v._2 -> ref)
        val files = rows.groupMap(_._1)((_, id, name, at, ct, internal) =>
          ImportService.EmbedFile(id, name, at, ct, internal)
        )
        def find(task: UUID, when: Option[Instant], internalOk: Boolean)(name: String) =
          ImportService.pickAttachment(files.getOrElse(task, Nil), name, when, internalOk).map(f =>
            JiraWiki.Embed(s"/api/attachments/${f.id}", f.contentType.toLowerCase.startsWith("image/"))
          )
        (
          // 説明は最後に書き直したものなので、同じ名前なら一番新しい添付. "ユーザ"にも見えるので、内部の添付は避ける
          tasks.importedDescriptions(projectId, only).flatMap(_.traverse { (id, doc) =>
            JiraWiki.resolveAttachments(doc, find(id, None, internalOk = false), original.get).traverse((d, n) =>
              tasks.setDescription(id, d, RichText.toPlain(d)).as(n)
            )
          }),
          // コメントは、その日時までに付いた一番新しい添付. 内部コメントなら内部の添付も使う
          tasks.importedComments(projectId, only).flatMap(_.traverse { (id, t, doc, at, internal) =>
            JiraWiki.resolveAttachments(doc, find(t, Some(at), internal), original.get).traverse((d, n) =>
              tasks.setCommentBody(id, d, RichText.toPlain(d)).as(n)
            )
          })
        ).mapN { (ds, cs) =>
          val done = (ds ++ cs).flatten
          (done.sum, done.size)
        }
      }

  /**
   * 前に取り込んだタスクの説明・コメントの添付の印（「📎 名前」など）を、付いている添付への埋め込みにする
   * （本体と添付を分けて取り込んだときの直し. Jira から取り直さない）.
   */
  def embed(projectId: UUID): IO[ImportEmbedResultDto] =
    embedAttachments(projectId, None).map((n, docs) => ImportEmbedResultDto(n, docs))

  /**
   * 名前を入れた、ここにいない人（元の名前の小文字 → 利用者）. 取り込みでは、ログインできない利用者として作る（同じ名前があれば使う）.
   * 確認では作らず、仮の ID にする.
   */
  private def newPeople(req: ImportReq): IO[Map[String, UUID]] =
    req.newPeople.toList.flatMap((k, v) => Some(v.trim.take(100)).filter(_.nonEmpty).map(k.trim.toLowerCase -> _))
      .traverse((k, n) => (if req.dryRun then IO(UUID.randomUUID()) else users.importedPerson(n)).map(k -> _))
      .map(_.toMap)

  /** 作成・更新・解決の日時. */
  private def stamps(r: ImportRow, zone: ZoneId): (Option[Instant], Option[Instant], Option[Instant]) = {
    def at(v: Option[String]) = v.flatMap(ImportService.dateTime(_, zone))
    (at(r.created), at(r.updated), at(r.resolved))
  }

  /** コメント（日時・作成者・本文・内部か）. raw なら「日時;作成者;本文」を分ける. 日時が読めなければ None. */
  private def commentParts(c: ImportComment, zone: ZoneId): (Option[Instant], Option[String], String, Boolean) =
    if c.raw then {
      val (at, a, body) = ImportService.comment(c.body)
      (at.map(_.atZone(zone).toInstant), a, body, false)
    } else
      (c.at.flatMap(ImportService.dateTime(_, zone)), c.author.map(_.trim).filter(_.nonEmpty), c.body.trim, c.internal)

  /** 添付ファイル（日時・作成者・名前・URL・内部か）. URL がなければ None. */
  private def attachmentParts(a: ImportAttachment,
                              zone: ZoneId): Option[(Option[Instant], Option[String], String, String, Boolean)] =
    if a.raw then
      ImportService.attachment(a.url).map((at, by, name, url) =>
        (at.map(_.atZone(zone).toInstant), by, name, url, false)
      )
    else
      Some(a.url.trim).filter(u => u.startsWith("https://") || u.startsWith("http://")).map(url =>
        (
          a.at.flatMap(ImportService.dateTime(_, zone)),
          a.author.map(_.trim).filter(_.nonEmpty),
          a.name.map(_.trim).filter(_.nonEmpty).getOrElse(ImportService.nameOf(url)),
          url,
          a.internal
        )
      )

  /** 1 行で取り込むコメント（タスク・作成者・本文・平文・日時・内部か）. */
  private final case class PlannedComment(task: Option[UUID],
                                          author: UUID,
                                          doc: Json,
                                          text: String,
                                          at: Option[Instant],
                                          internal: Boolean)

  private def runWith(op: Op,
                      projectId: UUID,
                      req: ImportReq,
                      keyFieldId: Option[UUID],
                      jira: Option[(JiraAuth, Uri)]): Res[ImportResultDto] =
    (
      projects.statuses(projectId),
      projects.sprints(projectId, includeClosed = true),
      projects.audience(projectId, cfg.adminGroups),
      projects.requesters(projectId, cfg.adminGroups),
      tasks.importRefs(projectId),
      newPeople(req),
      projects.fields(projectId),
      help.groups(projectId),
      help.project(projectId).map(_.exists(_.helpdesk)),
      tasks.numbers(projectId)
    ).tupled.flatMap { (sts, sprints, aud, rq, imported, made, fieldDefs, groups, helpdesk, used) =>
      users.namesAndEmails((aud ++ rq).map(_.id)).map(all =>
        (sts, sprints, aud.map(_.id).toSet, rq.map(_.id).toSet, all, imported, made, fieldDefs, groups, helpdesk, used)
      )
    }.flatMap {
      (sts, sprints, agents, requesterIds, all, imported, made, fieldDefs, groups, helpdesk, used) =>
        // members は報告者・コメントの作成者にできる人（ヘルプデスクの"ユーザ"を含む）. 担当者は agents（閲覧以上）だけ
        val members = all.map(_._1).toSet
        val warnings = List.newBuilder[String]
        // 解決できなかったものの行番号（"people"・"fields"・"shareGroups"・"shareUsers"）
        val unresolved = scala.collection.mutable.Map.empty[String, Set[Int]].withDefaultValue(Set.empty)
        def miss(kind: String, row: Int): Unit = unresolved(kind) = unresolved(kind) + row
        val zone = Op.zone(cfg.timezone)
        // 確認では作らず、作るスプリントを知らせる（取り込みでは run で作ってある）
        missingSprints(req, sprints).foreach(n => warnings += s"スプリント「$n」を、完了済みのスプリントとして作ります")

        // 画面で対応付けた人（元の名前 → メンバー. 空文字・メンバーでない ID は空にする）
        // 名前を入れた、ここにいない人（ログインできない利用者として作った. 担当者にもする）が優先
        val placeholders = made.values.toSet
        val people = req.people.map((k, v) =>
          k.trim.toLowerCase -> scala.util.Try(UUID.fromString(v.trim)).toOption.filter(members)
        ) ++ made.map((k, id) => k -> Some(id))
        def byName(n: String, among: UUID => Boolean = _ => true): Option[UUID] =
          all.find((id, name, email) => among(id) && (name.toLowerCase == n || email.exists(_.toLowerCase == n))).map(
            _._1
          )

        /** 対応付けた人か、名前かメールでメンバーを探す（警告は出さない）。 */
        def member(v: String): Option[UUID] = {
          val n = v.trim.toLowerCase
          people.getOrElse(n, byName(n))
        }
        def who(row: Int, v: Option[String], assignee: Boolean): Option[UUID] =
          v.map(_.trim).filter(_.nonEmpty).flatMap { name =>
            val n = name.toLowerCase
            val found = people.get(n) match {
              case Some(id) => id
              case None => byName(n).orElse {
                  miss("people", row)
                  warnings += s"${row}行目: 「$name」はプロジェクトのメンバーにいないため空にしました"; None
                }
            }
            found.filter(id =>
              !assignee || agents(id) || placeholders(id) || {
                warnings += s"${row}行目: 「$name」はユーザ（問い合わせ）のため、担当者を空にしました"; false
              }
            )
          }

        /** カスタムフィールドの値（名前か ID → フィールドの ID → 値. 読めない値は入れずに知らせる）. */
        def fieldsOf(row: Int, r: ImportRow): Map[String, Json] =
          r.fields.toList.flatMap { (k, v) =>
            val key = k.trim
            fieldDefs.find(f => f.id.toString == key || f.name == key)
              .orElse(fieldDefs.filter(_.name.equalsIgnoreCase(key)) match {
                case List(f) => Some(f)
                case _ => None
              }) match {
              case None =>
                miss("fields", row); warnings += s"${row}行目: カスタムフィールド「$key」がないため入れません"; None
              case Some(f) => ImportService.fieldValue(f, v, zone) match {
                  case Some(j) => Some(f.id.toString -> j)
                  case None if v.isNull || v.asString.exists(_.trim.isEmpty) => None
                  case None =>
                    miss("fields", row)
                    warnings +=
                      s"${row}行目: カスタムフィールド「${f.name}」の値「${v.asString.getOrElse(v.noSpaces).take(80)}」を読めないため入れません"
                    None
                }
            }
          }.toMap

        // ユーザのグループの「親 › 子」の名前
        val groupPath: Map[UUID, String] = {
          val byId = groups.map(g => g.id -> g).toMap
          def path(g: RequesterGroupDto, seen: Set[UUID]): List[String] =
            g.parentId.filterNot(seen).flatMap(byId.get).fold(List(g.name))(p => path(p, seen + g.id) :+ g.name)
          groups.map(g => g.id -> path(g, Set.empty).mkString(" › ")).toMap
        }
        def normPath(s: String) = s.split("[›>/]").map(_.trim).filter(_.nonEmpty).mkString(" › ")

        /** 共有先（グループ・"ユーザ"）. 見つからないものは知らせて外す. */
        def sharesOf(row: Int, r: ImportRow): (List[UUID], List[UUID]) = {
          val gs = r.shareGroups.map(_.trim).filter(_.nonEmpty).distinct.flatMap { g =>
            val p = normPath(g)
            groups.find(_.id.toString == g).orElse(groups.find(x => groupPath.get(x.id).contains(p)))
              .orElse(groups.filter(_.name == g) match {
                case List(x) => Some(x)
                case _ => None
              }) match {
              case Some(x) => Some(x.id)
              case None =>
                miss("shareGroups", row); warnings += s"${row}行目: 共有先のグループ「$g」が見つからないため共有しません"; None
            }
          }
          val us = r.shareUsers.map(_.trim).filter(_.nonEmpty).distinct.flatMap { u =>
            val n = u.toLowerCase
            scala.util.Try(UUID.fromString(u)).toOption.filter(requesterIds)
              .orElse(people.get(n).flatten.filter(requesterIds))
              .orElse(byName(n, requesterIds)) match {
              case Some(id) => Some(id)
              case None =>
                miss("shareUsers", row)
                warnings += s"${row}行目: 共有先の「$u」がユーザ（問い合わせ）のメンバーにいないため共有しません"; None
            }
          }
          (gs.distinct, us.distinct)
        }

        // すでに取り込んだ課題（同じ元の課題キー）の行は、タスクを作らず、コメントと添付ファイルだけを足す
        def existing(r: ImportRow): Option[UUID] = keyOf(r).flatMap(imported.get).map(_._1)
        val (appendRows, newRows) = req.rows.zipWithIndex.partition((r, _) => existing(r).isDefined)
        // 親を先に作る（ref が取り込みの中にある親子だけをつなぐ）
        val refs = newRows.flatMap(_._1.ref).toSet
        val (parents, children) = newRows.partition((r, _) => !r.parentRef.exists(refs))
        // 完了済みのスプリントには、タスクを作ってから入れる（完了済みのスプリントへは作れないため）. 行 → スプリント
        val closedFor = scala.collection.mutable.Map.empty[Int, UUID]
        val prepared = (parents ++ children).map {
          (r, i) =>
            {
              val row = i + 1
              val (st, sw) = r.status.fold((None: Option[UUID], None: Option[String]))(statusFor(sts, _))
              sw.foreach(w => warnings += s"${row}行目: $w")
              // 完了済みのスプリントには終わったタスクだけを入れ、終わっていないものはバックログへ（スプリントを完了したときと同じ）.
              // 確認のときは、作るスプリントがまだないので入れない（作ることは上でまとめて知らせる）
              val finished = st.flatMap(id => sts.find(_.id == id)).exists(_.category == StatusCategory.Done)
              val sp = r.sprint.map(_.trim).filter(_.nonEmpty).flatMap(n => sprints.find(_.name == n)).flatMap { x =>
                if x.state != "closed" then Some(x.id)
                else if finished then { closedFor(row) = x.id; None }
                else { warnings += s"${row}行目: 終わっていないため、完了済みのスプリント「${x.name}」ではなくバックログに入れました"; None }
              }
              val start = r.startDate.flatMap(d => date(d).orElse { warnings += s"${row}行目: 開始日「$d」を読めません"; None })
              val due = r.dueDate.flatMap(d => date(d).orElse { warnings += s"${row}行目: 期日「$d」を読めません"; None })
              r.priority.filter(p => Priority.parse(p).isEmpty).foreach(p =>
                warnings += s"${row}行目: 優先度「$p」を読めないため「中」にしました"
              )
              r.taskType.filter(t => TaskType.parse(t).isEmpty).foreach(t =>
                warnings += s"${row}行目: 種類「$t」を読めないため「タスク」にしました"
              )
              List("作成日時" -> r.created, "更新日時" -> r.updated, "解決日時" -> r.resolved).foreach((w, v) =>
                v.map(_.trim).filter(d => d.nonEmpty && ImportService.dateTime(d, zone).isEmpty).foreach(d =>
                  warnings += s"${row}行目: ${w}「$d」を読めないため、取り込んだ日時にしました"
                )
              )
              (
                row,
                r,
                st,
                sp,
                who(row, r.assignee, assignee = true),
                who(row, r.reporter, assignee = false),
                start,
                due.filter(d => start.forall(s => !d.isBefore(s))),
                fieldsOf(row, r),
                sharesOf(row, r)
              )
            }
        }
        val bad = prepared.filter(_._2.title.trim.isEmpty).map(_._1)
        bad.foreach(r => warnings += s"${r}行目: タイトルがないため取り込みません")
        val good0 = prepared.filterNot(p => bad.contains(p._1))
        // 元の課題キーの番号をそろえる（keepNumbers）: 「<このプロジェクトのキー>-<番号>」の行をその番号で作る. 番号が読めない行・
        // 削除していないタスクとぶつかる行・ほかの行と重なる行は作らない（連番で作ると、あとの行の番号とぶつかるため）
        val (projectKey, usedNumbers) = used
        val numberRe = ("(?i)^" + java.util.regex.Pattern.quote(projectKey) + "-([0-9]{1,9})$").r
        val numbers = scala.collection.mutable.Map.empty[Int, Long]
        val good =
          if !req.keepNumbers then good0
          else {
            val taken = scala.collection.mutable.Map.empty[Long, Int]
            good0.sortBy(_._1).filter { p =>
              val row = p._1
              keyOf(p._2).flatMap(k => numberRe.findFirstMatchIn(k.trim)).flatMap(_.group(1).toLongOption).filter(_ >
                0) match {
                case None =>
                  warnings += s"${row}行目: 元の課題キー「${keyOf(p._2).getOrElse("")}」から $projectKey の番号を読めないため取り込みません"
                  false
                case Some(n) if usedNumbers.get(n).contains(false) =>
                  warnings += s"${row}行目: $projectKey-$n はすでにあるため取り込みません"; false
                case Some(n) if taken.contains(n) =>
                  warnings += s"${row}行目: $projectKey-$n は ${taken(n)}行目と重なるため取り込みません"; false
                case Some(n) =>
                  if usedNumbers.get(n).contains(true) then
                    warnings += s"${row}行目: 削除したタスクの $projectKey-$n の番号を使います"
                  taken(n) = row; numbers(row) = n; true
              }
            }.sortBy(p => prepared.indexWhere(_._1 == p._1))
          }
        // 添付ファイル・コメントを足す行（行番号・行・すでにあるタスク）
        val appends = appendRows.map((r, i) => (i + 1, r, existing(r).get))
        // 添付ファイルの URL と、コメントの日時を確かめる（作る行と足す行の両方）
        (good.map(p => (p._1, p._2)) ++ appends.map((row, r, _) => (row, r))).foreach { (row, r) =>
          r.attachments.filter(a => attachmentParts(a, zone).isEmpty).foreach(a =>
            warnings += s"${row}行目: 添付ファイル「${a.url.take(80)}」の URL を読めません"
          )
          r.comments.filter(c => !c.raw && c.at.exists(d => ImportService.dateTime(d, zone).isEmpty)).foreach(c =>
            warnings += s"${row}行目: コメントの日時「${c.at.getOrElse("")}」を読めないため、取り込んだ日時にしました"
          )
          // 対応付けた人（空にしたものを含む）は知らせない
          r.comments.flatMap(c => commentParts(c, zone)._2).distinct
            .filter(a => !people.contains(a.trim.toLowerCase) && member(a).isEmpty).foreach { a =>
              miss("people", row)
              warnings += s"${row}行目: コメントの作成者「$a」はメンバーにいないため、取り込んだ人の名前で作り、本文の先頭に元の作成者を書きます"
            }
        }
        // リンクの相手が、今回の取り込みにも前に取り込んだタスクにもなければ、張れない
        val known = imported.keySet ++ good.flatMap(p => keyOf(p._2))
        good.foreach { p =>
          p._2.links.map(_.ref.trim).filter(r => r.nonEmpty && !known(r)).distinct.foreach(r =>
            warnings += s"${p._1}行目: リンクの相手「$r」は取り込まれていないため、リンクを張りません"
          )
        }
        val attachCount = (good.map(_._2) ++ appends.map(_._2)).map(_.attachments.size).sum
        if attachCount > 0 && jira.isEmpty then
          warnings += s"添付ファイル $attachCount 件は、Jira の認証を入れていないため取り込みません"
        else if attachCount > 0 && !files.available then
          warnings += s"添付ファイルの保存先が設定されていないため、添付ファイル $attachCount 件は取り込みません"

        /** 取り込むコメント（足す行では、すでにある同じコメント〈同じ日時・本文〉を除く）と、除いた数. */
        def plan(rows: List[(Int, ImportRow, Option[UUID])]): IO[(List[PlannedComment], Int)] =
          tasks.commentKeys(rows.flatMap(_._3).toSet).map { have =>
            val byTask = have.groupBy(_._1)
            val all = rows.flatMap { (_, r, task) =>
              r.comments.map(commentParts(_, zone)).filter(_._3.nonEmpty).map { (at, author, body, internal) =>
                val by = author.flatMap(member)
                // 作成者がメンバーにいなければ、取り込んだ人の名前で作り、元の作成者を先頭に書く
                val doc = withHead(author.filter(_ => by.isEmpty).map(a => s"Jira でのコメント（$a）"), toDoc(req, body))
                PlannedComment(task, by.getOrElse(op.userId), doc, RichText.toPlain(doc), at, internal)
              }
            }
            val fresh = all.filterNot(c =>
              c.task.exists(t =>
                byTask.getOrElse(t, Nil).exists((_, at, text) => text == c.text && c.at.forall(_ == at))
              )
            )
            (fresh, all.size - fresh.size)
          }

        // 警告は行の順に並べる
        def sorted() = warnings.result().sortBy(_.takeWhile(_.isDigit).toIntOption.getOrElse(0))
        def unresolvedRows() = unresolved.view.mapValues(_.toList.sorted).toMap
        val created = List.newBuilder[(Int, ImportRow, UUID)]
        if req.dryRun then
          plan(good.map(p => (p._1, p._2, None)) ++ appends.map((row, r, id) => (row, r, Some(id)))).map {
            (cs, skipped) =>
              Right(ImportResultDto(
                good.size,
                Map.empty,
                sorted(),
                comments = cs.size,
                attachments = attachCount,
                internalComments = cs.count(_.internal),
                appended = appends.size,
                skipped = skipped,
                unresolved = unresolvedRows()
              ))
          }
        else
          good.foldLeftM((Map.empty[String, (UUID, String)], 0)) {
            case ((keys, n), (row, r, st, sp, as, rp, start, due, fs, (gs, us))) =>
              for {
                labels <- r.labels.map(_.trim).filter(_.nonEmpty).distinct.traverse(l =>
                  projects.ensureLabel(projectId, l, None).map(_.id)
                )
                desc = r.description.map(_.trim).filter(_.nonEmpty).map(toDoc(req, _))
                parent = r.parentRef.flatMap(keys.get).map(_._1)
                res <- svc.create(
                  op,
                  projectId,
                  CreateTaskReq(
                    title = r.title.trim.take(500),
                    description = desc,
                    statusId = st,
                    sprintId = sp,
                    assigneeId = as,
                    reporterId = rp,
                    parentId = parent,
                    startDate = start.map(_.toString),
                    dueDate = due.map(_.toString),
                    labelIds = labels,
                    fields = fs ++ keyFieldId.zip(keyOf(r)).map((f, k) => f.toString -> Json.fromString(k)).toMap,
                    priority = r.priority.flatMap(Priority.parse),
                    taskType = r.taskType.flatMap(TaskType.parse)
                  ),
                  notify = false,
                  imported = placeholders,
                  // 問い合わせの印: 書いてあればそのとおり. なければ、ヘルプデスクで報告者がエージェントでない（"ユーザ"・取り込みで作った人）とき
                  inquiry = helpdesk && r.inquiry.getOrElse(rp.exists(id => !agents(id))),
                  number = numbers.get(row)
                )
                // 共有先（通知は出さない. 見えるようになった人はウォッチャーにする）
                _ <- res.toOption.filter(_ => gs.nonEmpty || us.nonEmpty).traverse_(t =>
                  help.setShares(t.id, projectId, gs, us, op.userId).map(_.left.foreach(e =>
                    warnings += s"${row}行目: 共有できませんでした（${e.message}）"
                  ))
                )
              } yield res match {
                case Right(t) =>
                  created += ((row, r, t.id))
                  (r.ref.fold(keys)(ref => keys.updated(ref, (t.id, t.key))), n + 1)
                case Left(f) => warnings += s"${row}行目: ${f.message}"; (keys, n)
              }
          }.flatMap { (keys, n) =>
            val done = created.result()
            val refs = done.flatMap((_, r, id) => keyOf(r).map(id -> _))
            // コメント・添付ファイルを入れる先（作ったタスクと、足す先のタスク）
            val targets = done ++ appends
            for {
              _ <- tasks.setImportRefs(refs)
              // 取り込み直しで inquiry を書いた行は、問い合わせの印を付け直す（ヘルプデスクのときだけ）
              _ <- tasks.setInquiry(appends.flatMap((_, r, id) => r.inquiry.map(i => id -> (helpdesk && i))))
              planned <-
                plan(done.map((row, r, id) => (row, r, Some(id))) ++ appends.map((row, r, id) => (row, r, Some(id))))
              (cs, skippedComments) = planned
              _ <- cs.traverse_(c => tasks.importComment(c.task.get, c.author, c.doc, c.text, c.at, c.internal))
              all <- tasks.importRefs(projectId)
              fresh = refs.map(_._2).toSet
              rewritten <- relink(projectId, all, fresh, appends.map(_._3).toSet)
              links <- link(op, done, all)
              got <- attach(op, targets, appends.map(_._3).toSet, jira, member, zone, w => warnings += w)
              (attached, skippedFiles) = got
              // すでに付いていた添付（取らなかったもの）も含めて、本文に埋め込む
              embeds <- embedAttachments(projectId, Some(targets.map(_._3).toSet))
              _ <- tasks.setSprints(done.flatMap((row, _, id) => closedFor.get(row).map(id -> _)))
              // 最後に日時を元に戻す（ここまでの書き換えで更新日時が変わらないように. 足しただけのタスクは変えない）
              _ <- tasks.setImportDates(done.map { (_, r, id) =>
                val (c, u, x) = stamps(r, zone)
                (id, c, u, x)
              })
            } yield Right(ImportResultDto(
              n,
              keys.view.mapValues(_._2).toMap,
              sorted(),
              links,
              rewritten,
              cs.size,
              attached,
              internalComments = cs.count(_.internal),
              appended = appends.size,
              skipped = skippedComments + skippedFiles,
              unresolved = unresolvedRows(),
              embedded = embeds._1
            ))
          }
    }

  /**
   * 取り込んだタスクの説明・取り込んだコメントの、元の課題へのリンクを差し替える。今回取り込んだタスクはすべてのキーで、
   * 前に取り込んだタスクは今回取り込んだキーだけで差し替える（あとから書いた文章はなるべく変えない）。
   */
  private def relink(projectId: UUID,
                     all: Map[String, (UUID, String)],
                     fresh: Set[String],
                     touched: Set[UUID]): IO[Int] =
    if fresh.isEmpty && touched.isEmpty then IO.pure(0)
    else {
      // 今回作ったタスクと、コメントを足したタスクは、すべてのキーで差し替える
      val newIds = all.collect { case (k, (id, _)) if fresh(k) => id }.toSet ++ touched
      val every = all.view.mapValues(_._2).toMap
      val onlyFresh = every.filter((k, _) => fresh(k))
      def keysFor(taskId: UUID) = if newIds(taskId) then every else onlyFresh
      (
        tasks.importedDescriptions(projectId).flatMap(_.traverse { (id, doc) =>
          ImportLinks.rewrite(doc, keysFor(id)).traverse(d => tasks.setDescription(id, d, RichText.toPlain(d)))
            .map(_.fold(0)(_ => 1))
        }),
        tasks.importedComments(projectId).flatMap(_.traverse { (id, taskId, doc, _, _) =>
          ImportLinks.rewrite(doc, keysFor(taskId)).traverse(d => tasks.setCommentBody(id, d, RichText.toPlain(d)))
            .map(_.fold(0)(_ => 1))
        })
      ).mapN(_.sum + _.sum)
    }

  /**
   * 添付ファイルを Jira から取って、元の日時で付ける（作成者がメンバーにいなければ、取り込んだ人が付けたことにする）。
   * 足す先のタスク（appendTo）では、すでにある同じ添付（同じ名前・日時）は取らない。
   * 付けた数と、すでにあったので取らなかった数を返す。
   */
  private def attach(op: Op,
                     done: List[(Int, ImportRow, UUID)],
                     appendTo: Set[UUID],
                     jira: Option[(JiraAuth, Uri)],
                     member: String => Option[UUID],
                     zone: ZoneId,
                     warn: String => Unit): IO[(Int, Int)] =
    jira.filter(_ => files.available) match {
      case None => IO.pure((0, 0))
      case Some((auth, site)) =>
        tasks.attachmentKeys(appendTo).flatMap { have =>
          val byTask = have.groupBy(_._1)
          done.traverse { (row, r, id) =>
            val (dup, todo) = r.attachments.flatMap(attachmentParts(_, zone)).partition { (at, _, name, _, _) =>
              appendTo(id) && byTask.getOrElse(id, Nil).exists((_, n, t) => n == name && at.forall(_ == t))
            }
            todo.traverse { (at, author, name, url, internal) =>
              fetch.fetch(auth, site, url, name) { up =>
                val key = s"tasks/$id/${UUID.randomUUID()}"
                files.put(key, up).flatMap(_.traverse(sha =>
                  tasks.addAttachment(
                    id,
                    key,
                    up.name,
                    up.size,
                    up.contentType,
                    sha,
                    author.flatMap(member).getOrElse(op.userId),
                    at,
                    internal
                  )
                ))
              }.map {
                case Right(Some(_)) => 1
                case Right(None) => 0
                case Left(e) => warn(s"${row}行目: 添付ファイル「$name」: $e"); 0
              }
            }.map(got => (got.sum, dup.size))
          }.map(xs => (xs.map(_._1).sum, xs.map(_._2).sum))
        }
    }

  /** 課題どうしのリンクを張る（両方の課題に書かれた同じリンクは 1 本にする。すでにあるリンクは張らない）。 */
  private def link(op: Op, done: List[(Int, ImportRow, UUID)], all: Map[String, (UUID, String)]): IO[Int] = {
    val wanted = done.flatMap { (_, r, id) =>
      r.links.flatMap { l =>
        all.get(l.ref.trim).map(_._1).filter(_ != id).filter(_ => LinkKind.taskKinds.contains(l.kind)).map { other =>
          val (from, to) = if l.inward then (other, id) else (id, other)
          // 向きのある種類は「ブロックしている」「重複している」の側にそろえ、関連は ID の順にする
          l.kind match {
            case LinkKind.IsBlockedBy => (to, LinkKind.Blocks, from)
            case LinkKind.IsDuplicatedBy => (to, LinkKind.Duplicates, from)
            case LinkKind.Relates if from.toString > to.toString => (to, LinkKind.Relates, from)
            case k => (from, k, to)
          }
        }
      }
    }.distinct
    wanted.traverse { (from, kind, to) =>
      // 相手の側から逆の種類で張ったリンクも同じもの（複製元は向きが逆だと別のもの）
      val reverse = Option.when(kind != LinkKind.Clones)(LinkKind.inverse(kind))
      (tasks.hasLink(from, kind, to), reverse.fold(IO.pure(false))(k => tasks.hasLink(to, k, from)))
        .mapN(_ || _).flatMap {
          case true => IO.pure(0)
          case false => tasks.addLink(from, kind, Some(to), None, "", op.userId).as(1)
        }
    }.map(_.sum)
  }
}

object ImportService {

  /** 1 回の取り込みのコメント・添付ファイルの数の上限（多ければ、行を分けて流す. 添付は Jira から取るので時間がかかる）. */
  val MaxComments = 5000
  val MaxAttachments = 300

  /** 本文に埋め込む候補の添付. */
  final case class EmbedFile(id: UUID, name: String, at: Instant, contentType: String, internal: Boolean)

  /**
   * 本文の添付の名前に当てる添付を選ぶ. 同じ名前が複数あれば、when（コメントの日時）までに付いた一番新しいもの
   * （日時の丸めの違いのため 1 分は後でもよい. なければ一番古いもの）. when がなければ（説明）一番新しいもの.
   * internalOk でなければ内部の添付を避ける（内部の添付しかなければそれを使う. エージェントには見える）.
   */
  def pickAttachment(files: List[EmbedFile],
                     name: String,
                     when: Option[Instant],
                     internalOk: Boolean): Option[EmbedFile] = {
    val same = files.filter(_.name.trim == name.trim)
    val shown = if internalOk then same else same.filterNot(_.internal)
    val pool = if shown.nonEmpty then shown else same
    when match {
      case None => pool.maxByOption(_.at)
      case Some(t) => pool.filter(!_.at.isAfter(t.plusSeconds(60))).maxByOption(_.at).orElse(pool.minByOption(_.at))
    }
  }

  /** URL の最後の部分（ファイルの名前）. */
  def nameOf(url: String): String = scala.util.Try(java.net.URLDecoder.decode(
    url.takeWhile(c => c != '?' && c != '#').split('/').lastOption.getOrElse(""),
    "UTF-8"
  )).getOrElse("")

  /**
   * カスタムフィールドの値を、種類に合わせて読む（読めなければ None）. テキストは数・真偽も文字にする.
   * 日時は Jira の書式・ISO 8601 を読み、タイムゾーン付きの ISO 8601 にする. チェックボックスは配列か「,」「、」区切り.
   */
  def fieldValue(f: CustomFieldDto, v: Json, zone: ZoneId): Option[Json] = {
    val str = v.asString.map(_.trim).orElse(v.asNumber.map(_.toString)).orElse(v.asBoolean.map(_.toString))
    f.kind match {
      case FieldKind.Text | FieldKind.Textarea => str.filter(_.nonEmpty).map(Json.fromString)
      case FieldKind.Url => str.filter(FieldValues.url).map(Json.fromString)
      case FieldKind.DateTime =>
        str.filter(_.nonEmpty).flatMap(s =>
          if FieldValues.dateTime(s) then Some(s)
          else dateTime(s, zone).map(_.atZone(zone).toOffsetDateTime.toString)
        ).map(Json.fromString)
      case FieldKind.Checkbox =>
        val vs = v.as[List[String]].toOption.orElse(str.map(_.split("[,、]").toList)).getOrElse(Nil).map(_.trim)
          .filter(_.nonEmpty).distinct
        Option.when(vs.nonEmpty && vs.forall(f.options.contains))(Json.fromValues(vs.map(Json.fromString)))
      case _ => str.filter(f.options.contains).map(Json.fromString)
    }
  }

  /** 日本語の画面の Jira の書き出し（30/11/26 10:00 午後. 日/月/年の下2桁）. 日付だけのものは最後 */
  private[api] val jiraJa =
    List("d/M/yy h:mm a", "d/M/yy H:mm", "d/M/yy").map(p => DateTimeFormatter.ofPattern(p, Locale.JAPANESE))

  private val jiraDateTime =
    List("d/MMM/yy h:mm a", "d/MMM/yy H:mm", "yyyy-MM-dd H:mm", "yyyy/MM/dd H:mm", "yyyy-MM-dd'T'HH:mm[:ss]")
      .map(p => DateTimeFormatter.ofPattern(p, Locale.ENGLISH)) ++ jiraJa.take(2)

  /** 日時（Jira の 15/Nov/26 10:05 AM・30/11/26 10:05 午後、2026-11-15 10:05、Jira の API の 2026-11-15T10:05:00.000+0900、日付だけなど）。 */
  def dateTime(s: String, zone: ZoneId): Option[Instant] = {
    val t = s.trim
    val offset = List("yyyy-MM-dd'T'HH:mm:ss[.SSS]XX", "yyyy-MM-dd'T'HH:mm:ss[.SSS]XXX")
      .map(p => DateTimeFormatter.ofPattern(p, Locale.ENGLISH))
    if t.isEmpty then None
    else
      offset.iterator.flatMap(f => scala.util.Try(OffsetDateTime.parse(t, f).toInstant).toOption).nextOption()
        .orElse(jiraDateTime.iterator.flatMap(f => scala.util.Try(LocalDateTime.parse(t, f)).toOption).nextOption()
          .map(_.atZone(zone).toInstant))
        .orElse(
          (List("d/MMM/yy", "yyyy/MM/dd", "yyyy-MM-dd").map(p => DateTimeFormatter.ofPattern(p, Locale.ENGLISH)) ++
            jiraJa.drop(2)).iterator
            .flatMap(f => scala.util.Try(LocalDate.parse(t, f)).toOption).nextOption()
            .map(_.atStartOfDay(zone).toInstant)
        )
  }

  /**
   * Jira の書き出しの添付ファイル「日時;作成者;名前;URL」を分ける（URL だけでもよい。名前がなければ URL の最後の部分）。
   * URL がなければ None.
   */
  def attachment(raw: String): Option[(Option[LocalDateTime], Option[String], String, String)] = {
    val t = raw.trim
    val i = math.max(t.lastIndexOf(";https://"), t.lastIndexOf(";http://"))
    if i >= 0 then {
      val url = t.substring(i + 1).trim
      t.substring(0, i).split(";", 3) match {
        case Array(d, a, name) =>
          val at =
            jiraDateTime.iterator.flatMap(f => scala.util.Try(LocalDateTime.parse(d.trim, f)).toOption).nextOption()
          Some((at, Some(a.trim).filter(_.nonEmpty), Some(name.trim).filter(_.nonEmpty).getOrElse(nameOf(url)), url))
        case parts => Some((None, None, Some(parts.last.trim).filter(_.nonEmpty).getOrElse(nameOf(url)), url))
      }
    } else if t.startsWith("https://") || t.startsWith("http://") then Some((None, None, nameOf(t), t))
    else None
  }

  /** Jira の書き出しのコメント「日時;作成者;本文」を分ける（日時が読めなければ、全体を本文にする）。 */
  def comment(raw: String): (Option[LocalDateTime], Option[String], String) =
    raw.split(";", 3) match {
      case Array(d, a, body) =>
        jiraDateTime.iterator.flatMap(f => scala.util.Try(LocalDateTime.parse(d.trim, f)).toOption).nextOption() match {
          case Some(t) => (Some(t), Some(a.trim).filter(_.nonEmpty), body.trim)
          case None => (None, None, raw.trim)
        }
      case _ => (None, None, raw.trim)
    }
}
