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
 * 添付ファイルは、Jira の認証があれば Jira から取って、元の日時で付ける（JiraFetch）。
 */
final class ImportService(projects: ProjectStore,
                          users: UserStore,
                          tasks: TaskStore,
                          svc: TaskService,
                          files: Attachments,
                          fetch: JiraFetch,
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
   * 取り込んだタスクの説明・コメントの添付ファイルの画像・リンク（jira-attachment:名前）を、取り込んだ添付の URL にする
   * （そのタスクの添付を先に探し、なければ今回取り込んだほかのタスクの添付. 取れなかったものは名前の文字にする）.
   */
  private def resolveAttachments(projectId: UUID, ids: Set[UUID], urls: Map[UUID, Map[String, String]]): IO[Unit] = {
    val every = urls.values.foldLeft(Map.empty[String, String])(_ ++ _)
    def forTask(id: UUID) = every ++ urls.getOrElse(id, Map.empty)
    (
      tasks.importedDescriptions(projectId, Some(ids)).flatMap(_.traverse_ { (id, doc) =>
        JiraWiki.resolveAttachments(doc, forTask(id)).traverse_(d => tasks.setDescription(id, d, RichText.toPlain(d)))
      }),
      tasks.importedComments(projectId, Some(ids)).flatMap(_.traverse_ { (id, t, doc) =>
        JiraWiki.resolveAttachments(doc, forTask(t)).traverse_(d => tasks.setCommentBody(id, d, RichText.toPlain(d)))
      })
    ).tupled.void
  }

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
      newPeople(req)
    ).tupled.flatMap { (sts, sprints, aud, rq, imported, made) =>
      users.namesAndEmails((aud ++ rq).map(_.id)).map((sts, sprints, aud.map(_.id).toSet, _, imported, made))
    }.flatMap {
      (sts, sprints, agents, all, imported, made) =>
        // members は報告者・コメントの作成者にできる人（ヘルプデスクの"ユーザ"を含む）. 担当者は agents（閲覧以上）だけ
        val members = all.map(_._1).toSet
        val warnings = List.newBuilder[String]
        val zone = Op.zone(cfg.timezone)
        // 確認では作らず、作るスプリントを知らせる（取り込みでは run で作ってある）
        missingSprints(req, sprints).foreach(n => warnings += s"スプリント「$n」を、完了済みのスプリントとして作ります")

        // 画面で対応付けた人（元の名前 → メンバー. 空文字・メンバーでない ID は空にする）
        // 名前を入れた、ここにいない人（ログインできない利用者として作った. 担当者にもする）が優先
        val placeholders = made.values.toSet
        val people = req.people.map((k, v) =>
          k.trim.toLowerCase -> scala.util.Try(UUID.fromString(v.trim)).toOption.filter(members)
        ) ++ made.map((k, id) => k -> Some(id))
        def byName(n: String): Option[UUID] =
          all.find((_, name, email) => name.toLowerCase == n || email.exists(_.toLowerCase == n)).map(_._1)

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
                  warnings += s"${row}行目: 「$name」はプロジェクトのメンバーにいないため空にしました"; None
                }
            }
            found.filter(id =>
              !assignee || agents(id) || placeholders(id) || {
                warnings += s"${row}行目: 「$name」はユーザ（問い合わせ）のため、担当者を空にしました"; false
              }
            )
          }
        // 親を先に作る（ref が取り込みの中にある親子だけをつなぐ）
        val refs = req.rows.flatMap(_.ref).toSet
        val (parents, children) = req.rows.zipWithIndex.partition((r, _) => !r.parentRef.exists(refs))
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
              r.attachments.filter(a => ImportService.attachment(a).isEmpty).foreach(a =>
                warnings += s"${row}行目: 添付ファイル「${a.take(80)}」の URL を読めません"
              )
              (
                row,
                r,
                st,
                sp,
                who(row, r.assignee, assignee = true),
                who(row, r.reporter, assignee = false),
                start,
                due.filter(d => start.forall(s => !d.isBefore(s)))
              )
            }
        }
        val bad = prepared.filter(_._2.title.trim.isEmpty).map(_._1)
        bad.foreach(r => warnings += s"${r}行目: タイトルがないため取り込みません")
        // リンクの相手が、今回の取り込みにも前に取り込んだタスクにもなければ、張れない
        val known = imported.keySet ++ prepared.filterNot(p => bad.contains(p._1)).flatMap(p => keyOf(p._2))
        prepared.filterNot(p => bad.contains(p._1)).foreach { p =>
          p._2.links.map(_.ref.trim).filter(r => r.nonEmpty && !known(r)).distinct.foreach(r =>
            warnings += s"${p._1}行目: リンクの相手「$r」は取り込まれていないため、リンクを張りません"
          )
        }
        val attachCount = prepared.filterNot(p => bad.contains(p._1)).map(_._2.attachments.size).sum
        if attachCount > 0 && jira.isEmpty then
          warnings += s"添付ファイル $attachCount 件は、Jira の認証を入れていないため取り込みません"
        else if attachCount > 0 && !files.available then
          warnings += s"添付ファイルの保存先が設定されていないため、添付ファイル $attachCount 件は取り込みません"
        // 警告は行の順に並べる
        def sorted() = warnings.result().sortBy(_.takeWhile(_.isDigit).toIntOption.getOrElse(0))
        val created = List.newBuilder[(Int, ImportRow, UUID)]
        if req.dryRun then IO.pure(Right(ImportResultDto(prepared.size - bad.size, Map.empty, sorted())))
        else
          prepared.filterNot(p => bad.contains(p._1)).foldLeftM((Map.empty[String, (UUID, String)], 0)) {
            case ((keys, n), (row, r, st, sp, as, rp, start, due)) =>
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
                    fields = keyFieldId.zip(keyOf(r)).map((f, k) => f.toString -> Json.fromString(k)).toMap,
                    priority = r.priority.flatMap(Priority.parse),
                    taskType = r.taskType.flatMap(TaskType.parse)
                  ),
                  notify = false,
                  imported = placeholders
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
            for {
              _ <- tasks.setImportRefs(refs)
              comments <- done.flatTraverse { (_, r, id) =>
                r.comments.map(ImportService.comment).filter(_._3.nonEmpty).traverse { (at, author, body) =>
                  val by = author.flatMap(member)
                  // 作成者がメンバーにいなければ、取り込んだ人の名前で作り、元の作成者を先頭に書く
                  val doc = withHead(author.filter(_ => by.isEmpty).map(a => s"Jira でのコメント（$a）"), toDoc(req, body))
                  tasks.importComment(
                    id,
                    by.getOrElse(op.userId),
                    doc,
                    RichText.toPlain(doc),
                    at.map(_.atZone(zone).toInstant)
                  )
                    .as(1)
                }
              }
              all <- tasks.importRefs(projectId)
              fresh = refs.map(_._2).toSet
              rewritten <- relink(projectId, all, fresh)
              links <- link(op, done, all)
              got <- attach(op, done, jira, member, zone, w => warnings += w)
              (attached, urls) = got
              _ <- resolveAttachments(projectId, done.map(_._3).toSet, urls)
              _ <- tasks.setSprints(done.flatMap((row, _, id) => closedFor.get(row).map(id -> _)))
              // 最後に日時を元に戻す（ここまでの書き換えで更新日時が変わらないように）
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
              comments.sum,
              attached
            ))
          }
    }

  /**
   * 取り込んだタスクの説明・取り込んだコメントの、元の課題へのリンクを差し替える。今回取り込んだタスクはすべてのキーで、
   * 前に取り込んだタスクは今回取り込んだキーだけで差し替える（あとから書いた文章はなるべく変えない）。
   */
  private def relink(projectId: UUID, all: Map[String, (UUID, String)], fresh: Set[String]): IO[Int] =
    if fresh.isEmpty then IO.pure(0)
    else {
      val newIds = all.collect { case (k, (id, _)) if fresh(k) => id }.toSet
      val every = all.view.mapValues(_._2).toMap
      val onlyFresh = every.filter((k, _) => fresh(k))
      def keysFor(taskId: UUID) = if newIds(taskId) then every else onlyFresh
      (
        tasks.importedDescriptions(projectId).flatMap(_.traverse { (id, doc) =>
          ImportLinks.rewrite(doc, keysFor(id)).traverse(d => tasks.setDescription(id, d, RichText.toPlain(d)))
            .map(_.fold(0)(_ => 1))
        }),
        tasks.importedComments(projectId).flatMap(_.traverse { (id, taskId, doc) =>
          ImportLinks.rewrite(doc, keysFor(taskId)).traverse(d => tasks.setCommentBody(id, d, RichText.toPlain(d)))
            .map(_.fold(0)(_ => 1))
        })
      ).mapN(_.sum + _.sum)
    }

  /**
   * 添付ファイルを Jira から取って、元の日時で付ける（作成者がメンバーにいなければ、取り込んだ人が付けたことにする）。
   * 付けた数と、タスクごとの添付の名前 → URL を返す（本文の画像・リンクの差し替えに使う）。
   */
  private def attach(op: Op,
                     done: List[(Int, ImportRow, UUID)],
                     jira: Option[(JiraAuth, Uri)],
                     member: String => Option[UUID],
                     zone: ZoneId,
                     warn: String => Unit): IO[(Int, Map[UUID, Map[String, String]])] =
    jira.filter(_ => files.available) match {
      case None => IO.pure((0, Map.empty))
      case Some((auth, site)) =>
        done.traverse { (row, r, id) =>
          r.attachments.flatMap(ImportService.attachment).traverse { (at, author, name, url) =>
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
                  at.map(_.atZone(zone).toInstant)
                )
              ))
            }.map {
              case Right(Some(aid)) => Some(name -> s"/api/attachments/$aid")
              case Right(None) => None
              case Left(e) => warn(s"${row}行目: 添付ファイル「$name」: $e"); None
            }
          }.map(got => id -> got.flatten.toMap)
        }.map(xs => (xs.map(_._2.size).sum, xs.toMap))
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
    def nameOf(url: String) = scala.util.Try(java.net.URLDecoder.decode(
      url.takeWhile(c => c != '?' && c != '#').split('/').lastOption.getOrElse(""),
      "UTF-8"
    )).getOrElse("")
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
