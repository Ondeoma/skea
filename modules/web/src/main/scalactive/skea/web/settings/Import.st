<script lang="scala">
import skea.web.*
import skea.web.parts.*
import io.circe.syntax.*
import org.scalajs.dom
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import skea.shared.*

// CSV・Jira（課題を CSV で書き出したもの）からの取り込み. 列の対応は見出しから推し、画面で直せる.
case class State(fileName: RV[String] = RV(""),
                 headers: RV[List[String]] = RV(Nil),
                 rows: RV[List[List[String]]] = RV(Nil),
                 mapping: RV[Map[String, String]] = RV(Map.empty),
                 result: RV[Option[(Boolean, ImportResultDto)]] = RV(None),
                 keepKey: RV[Boolean] = RV(false),
                 keepNumbers: RV[Boolean] = RV(false),
                 keyField: RV[String] = RV("Jira の課題キー"),
                 jiraSite: RV[String] = RV(""),
                 jiraEmail: RV[String] = RV(""),
                 jiraToken: RV[String] = RV(""),
                 people: RV[Map[String, String]] = RV(Map.empty),
                 members: RV[List[UserBrief]] = RV(Nil),
                 requesters: RV[List[UserBrief]] = RV(Nil),
                 newNames: RV[Map[String, String]] = RV(Map.empty),
                 act: ActionState)

def initState() = State(act = useAction())

def mounted(s: State): Unit = {
  Store.audience(Store.pid).foreach(s.members := _)
  Api.requesters(Store.pid).foreach(s.requesters := _)
}

/** 取り込む項目と、その見出しの候補（大文字小文字は区別しない）. */
val targets: List[(String, String, List[String])] = List(
  ("title", "タイトル（必須）", List("summary", "要約", "タイトル", "title", "概要", "件名")),
  ("ref", "元のID（親子をつなぐ）", List("issue key", "key", "id", "キー", "課題キー")),
  // Jira の「Parent」「親」は親の課題 ID なので、課題キーと突き合わせる「Parent key」「親キー」を先に探す
  ("parentRef", "親の元のID", List("parent key", "親キー", "parent", "親", "親課題", "親タスク")),
  ("key", "課題キー（課題リンクの差し替え）", List("issue key", "課題キー", "キー", "key")),
  ("description", "説明", List("description", "説明", "本文")),
  ("status", "ステータス", List("status", "ステータス", "状態")),
  ("taskType", "種類", List("issue type", "課題タイプ", "type", "種類", "トラッカー")),
  ("priority", "優先度", List("priority", "優先度")),
  ("assignee", "担当者（名前かメール）", List("assignee", "担当者", "担当")),
  ("reporter", "報告者（名前かメール）", List("reporter", "報告者", "起票者")),
  ("labels", "ラベル", List("labels", "label", "ラベル")),
  ("comments", "コメント", List("comment", "comments", "コメント")),
  ("startDate", "開始日", List("start date", "開始日", "start", "custom field (start date)", "カスタム フィールド (開始日)",
    "custom field (start date (migrated))", "カスタム フィールド (start date (migrated))")),
  ("dueDate", "期日", List("due date", "期日", "期限", "期限日", "due")),
  ("sprint", "スプリント", List("sprint", "スプリント")),
  ("created", "作成日時", List("created", "作成日", "作成日時")),
  ("updated", "更新日時", List("updated", "更新日", "更新日時")),
  ("resolved", "解決日時", List("resolved", "解決日", "解決日時")),
  ("attachments", "添付ファイル", List("attachment", "attachments", "添付ファイル", "添付"))
)

/**
 * 見出しから列の対応を推す. 候補の見出しが複数あれば、値の入っている列を先に選ぶ（Jira は使っていないフィールドの列も書き出す）.
 * Jira で親の課題キーの列がなく、Issue id と Parent id があれば、親子はそれでつなぐ.
 */
def guess(headers: List[String], rows: List[List[String]]): Map[String, String] = {
  val low = headers.map(_.replace("\uFEFF", "").trim.toLowerCase) // 先頭の BOM は外す
  def filled(i: Int) = rows.exists(_.lift(i).exists(_.trim.nonEmpty))
  def idx(names: List[String]): Option[Int] = {
    val found = names.map(n => low.indexOf(n)).filter(_ >= 0)
    found.find(filled).orElse(found.headOption)
  }
  val base = targets.flatMap((k, _, names) => idx(names).map(i => k -> i.toString)).toMap
  (idx(List("issue id", "課題 id")), idx(List("parent id")), idx(List("parent key", "親キー"))) match {
    case (Some(i), Some(p), None) => base ++ Map("ref" -> i.toString, "parentRef" -> p.toString)
    case _                        => base
  }
}

def isJira(s: State) = s.headers.mapC(h => h.exists(x => Set("issue key", "課題キー").contains(x.trim.toLowerCase)))

/**
 * Jira の書き出しの「担当者」「担当者 ID」のような列の組から、アカウント ID → 名前を作る
 * （コメントの作成者は ID で書き出されるため、名前に直してメンバーと突き合わせる）.
 */
def accountNames(hs: List[String], rows: List[List[String]]): Map[String, String] = {
  val norm = hs.map(_.trim.toLowerCase)
  def at(h: String) = norm.zipWithIndex.collect { case (x, i) if x == h => i }
  // 同じ見出しが複数あれば（ウォッチャーなど）、n 番目どうしを組にする
  val pairs = norm.distinct.flatMap(h => "^(.+?)\\s*id$".r.findFirstMatchIn(h).map(m => at(m.group(1).trim).zip(at(h)))).flatten
  (for {
    r <- rows
    (n, i) <- pairs
    name <- r.lift(n).map(_.trim).filter(_.nonEmpty)
    id <- r.lift(i).map(_.trim).filter(_.nonEmpty)
  } yield id -> name).toMap
}

/** コメント「日時;作成者;本文」の作成者が ID なら名前にする */
def renameAuthor(c: String, names: Map[String, String]): String = c.split(";", 3) match {
  case Array(d, a, body) => names.get(a.trim).fold(c)(n => s"$d;$n;$body")
  case _ => c
}

def pick(s: State, e: dom.Event): Unit = {
  Dom.takeFiles(e).headOption.foreach { file =>
    val reader = new dom.FileReader()
    reader.onload = (_: dom.Event) => {
      val all = Csv.parse(reader.result.asInstanceOf[String])
      s.fileName := file.name
      s.headers := all.headOption.getOrElse(Nil)
      s.rows := all.drop(1)
      s.mapping := guess(all.headOption.getOrElse(Nil), all.drop(1))
      s.result := None
      s.people := Map.empty
      // Jira のサイトは、添付ファイルの URL から推す
      if (s.jiraSite.v.isEmpty)
        build(s).iterator.flatMap(_.attachments).flatMap(a => "https?://[^/;\\s]+".r.findFirstIn(a.url)).nextOption().foreach(s.jiraSite := _)
    }
    reader.readAsText(file, "UTF-8")
  }
}

def setMap(s: State, key: String, v: String): Unit = s.mapping := (if (v.isEmpty) s.mapping.v - key else s.mapping.v.updated(key, v))

/** Jira の課題リンクの列（「Outward issue link (Blocks)」など）: 列の番号・リンクの種類・向き. */
def linkColumns(hs: List[String]): List[(Int, String, Boolean)] =
  hs.zipWithIndex.flatMap((h, i) => ImportLink.jiraColumn(h).map((k, in) => (i, k, in)))

/** 取り込む行（ラベルは同じ見出しの列をすべてまとめ、, ; で区切る）. */
def build(s: State): List[ImportRow] = {
  val m = s.mapping.v
  val hs = s.headers.v
  val linkCols = linkColumns(hs)
  // 同じ見出しの列をすべてまとめる（Jira はラベル・コメントを同じ見出しの複数の列に書き出す）
  def sameCols(k: String): List[Int] = m.get(k).flatMap(_.toIntOption).map(i => hs.indices.filter(j => hs(j).trim.equalsIgnoreCase(hs(i).trim)).toList).getOrElse(Nil)
  val labelCols = sameCols("labels")
  val commentCols = sameCols("comments")
  val attachCols = sameCols("attachments")
  val sprintCols = sameCols("sprint")
  val names = accountNames(hs, s.rows.v)
  s.rows.v.map { r =>
    def get(k: String): Option[String] = m.get(k).flatMap(_.toIntOption).flatMap(r.lift).map(_.trim).filter(_.nonEmpty)
    ImportRow(title = get("title").getOrElse(""), ref = get("ref"), description = get("description"), status = get("status"),
      assignee = get("assignee"), reporter = get("reporter"),
      labels = labelCols.flatMap(r.lift).flatMap(_.split("[,;、]").map(_.trim)).filter(_.nonEmpty).distinct,
      startDate = get("startDate"), dueDate = get("dueDate"), parentRef = get("parentRef"),
      // スプリントの列が複数あれば（Jira は過去のスプリントも書き出す）、最後のもの
      sprint = sprintCols.flatMap(r.lift).map(_.trim).filter(_.nonEmpty).lastOption.orElse(get("sprint")),
      priority = get("priority"), taskType = get("taskType"), key = get("key"),
      comments = commentCols.flatMap(r.lift).map(_.trim).filter(_.nonEmpty).map(c => ImportComment.raw(renameAuthor(c, names))),
      created = get("created"), updated = get("updated"), resolved = get("resolved"),
      attachments = attachCols.flatMap(r.lift).map(_.trim).filter(_.nonEmpty).map(ImportAttachment.raw),
      links = linkCols.flatMap((i, k, in) => r.lift(i).toList.flatMap(_.split("[,;\\s]+")).map(_.trim).filter(_.nonEmpty).map(ImportLink(k, _, in))))
  }.filter(r => r.title.nonEmpty || r.ref.nonEmpty)
}

def run(s: State, dryRun: Boolean): Unit = {
  val rows = build(s)
  if (rows.isEmpty) Toasts.show("取り込む行がありません（タイトルの列を選んでください）", error = true)
  else {
    // 添付ファイルがあり、トークンを入れたときだけ Jira の認証を送る（保存しない）
    val jira = Option.when(rows.exists(_.attachments.nonEmpty) && s.jiraToken.v.trim.nonEmpty)(
      JiraAuth(s.jiraSite.v.trim, Some(s.jiraEmail.v.trim).filter(_.nonEmpty), s.jiraToken.v.trim))
    val (made, people) = names(s).map(n => n -> personOf(s, n)).partition(_._2 == NewPerson)
    val req = ImportReq(rows, dryRun, Option.when(s.keepKey.v)(s.keyField.v.trim).filter(_.nonEmpty), jira, people.toMap, isJira(s).v,
      made.map((n, _) => n -> newName(s, n)).toMap, keepNumbers = s.keepNumbers.v)
    Toasts.report(s.act.run(Api.post[ImportResultDto](s"/api/projects/${Store.pid}/import", req.asJson))) { r =>
      s.result := Some((dryRun, r))
      if (!dryRun) { Toasts.show(s"${r.created} 件のタスクを取り込みました"); Store.reloadMeta(); Store.changed() }
    }
  }
}

/** 前に取り込んだタスクの本文の、添付の印（「📎 名前」）を、付いている添付の画像・リンクにする. */
def embed(s: State): Unit =
  Toasts.report(s.act.run(Api.post[ImportEmbedResultDto](s"/api/projects/${Store.pid}/import/embeds", io.circe.Json.obj()))) { r =>
    Toasts.show(if (r.embedded > 0) s"${r.documents} 件の説明・コメントで、添付 ${r.embedded} 件を埋め込みました" else "埋め込める添付はありませんでした")
  }

/** 取り込む元の人の名前（担当者・報告者・コメントの作成者. 出てくる順） */
def names(s: State): List[String] =
  build(s).flatMap(r => r.assignee.toList ++ r.reporter.toList ++ r.comments.flatMap(_.authorName)).map(_.trim).filter(_.nonEmpty).distinct

/** その名前の人をどのメンバーにするか（選んでいなければ、同じ名前のメンバー. いなければ空） */
def personOf(s: State, n: String): String =
  s.people.v.getOrElse(n, (s.members.v ++ s.requesters.v).find(_.name.equalsIgnoreCase(n)).fold("")(_.id.toString))

def peopleList(s: State) = computed { names(s) }
/** 人の対応で「名前を入れて作る」を選んだ印 */
val NewPerson = "new"

/** 作る人の名前（入れていなければ元の名前） */
def newName(s: State, n: String): String = s.newNames.v.getOrElse(n, n)

/** メンバーと、ヘルプデスクの"ユーザ"（報告者・コメントの作成者にだけなる）と、名前を入れて作る */
def memberOpts(s: State) = computed {
  s.members.v.map(u => Opt(u.id.toString, u.name)) ++ s.requesters.v.map(u => Opt(u.id.toString, s"${u.name}（ユーザ）")) :+
    Opt(NewPerson, "（名前を入れて作る）")
}
def personShows(s: State, n: String) = computed { personOf(s, n) }

def preview(s: State) = computed { build(s).take(8) }
def count(s: State) = computed { build(s).size }
def headerOpts(s: State) = s.headers.mapC(_.zipWithIndex.map((h, i) => Opt(i.toString, h)))
def loaded(s: State) = s.headers.mapC(_.nonEmpty)
def resultTitle(s: State) = s.result.mapC(_.fold("") { (dry, r) =>
  if (dry) s"確認: ${r.created} 件を取り込めます"
  else s"${r.created} 件を取り込みました" + (if (r.comments > 0) s"（コメント ${r.comments} 件）" else "") +
    (if (r.attachments > 0) s"（添付ファイル ${r.attachments} 件）" else "") +
    (if (r.links > 0) s"（課題のリンク ${r.links} 件）" else "") +
    (if (r.embedded > 0) s"（本文への添付の埋め込み ${r.embedded} 件）" else "") +
    (if (r.rewritten > 0) s"。${r.rewritten} 件の説明の課題リンクを、取り込んだタスクへのリンクにしました" else "")
})
def hasAttach(s: State) = s.mapping.mapC(_.contains("attachments"))
def linkCount(s: State) = s.headers.mapC(hs => linkColumns(hs).size)
def warnings(s: State) = s.result.mapC(_.map(_._2.warnings).getOrElse(Nil))
def headerIdx(s: State) = s.headers.mapC(_.zipWithIndex)
def template(): Unit = {
  val head = List("タイトル", "ID", "親", "説明", "ステータス", "担当者", "報告者", "ラベル", "開始日", "期日", "スプリント").map(Csv.quote).mkString(",")
  val ex = List("ログイン画面を作る", "A-1", "", "画面の設計と実装", "進行中", "", "", "UI,画面", "2026-11-16", "2026-11-30", "").map(Csv.quote).mkString(",")
  val ex2 = List("パスワードの再設定", "A-2", "A-1", "", "作業前", "", "", "", "", "2026-12-05", "").map(Csv.quote).mkString(",")
  Csv.download("skea-import-sample.csv", List(head, ex, ex2))
}
/** このプロジェクトのキー（番号をそろえる説明に出す）. */
def projectKey = Store.meta.mapC(_.map(_.project.key).getOrElse(""))
</script>

<template>
  <section>
    <h2>取り込み（CSV・Jira）</h2>
    <p class="muted small">CSV のタスクを、このプロジェクトに取り込みます。Jira は「課題の検索 → エクスポート → CSV（すべてのフィールド）」で書き出したファイルをそのまま使えます。
      ステータス・担当者・ラベル・スプリントは名前で探し、見つからないステータスは名前から推した区分（完了・進行中など）にします。ラベルはなければ作ります。
      担当の通知は送りません。</p>
    <p class="muted small">コメントは元の日時で取り込みます（作成者がメンバーにいなければ、取り込んだ人の名前で作り、先頭に元の作成者を書きます）。
      説明・コメントの中の課題へのリンク（課題の URL・課題キー）は、取り込んだタスクへのリンクに差し替えます。前に取り込んだタスクの説明にある、今回取り込む課題へのリンクも差し替えます。
      Jira の課題リンク（Blocks・Duplicate・Cloners・Relates など）は、相手の課題も取り込まれていればタスクのリンクにします。
      作成・更新・解決の日時は、元の日時にします。</p>
    <p class="muted small">説明・コメントの中の画像・添付へのリンクは、タスクに付いた添付の画像・リンクにします。添付をあとから（取り込み直しで）付けたときも埋め込みます。
      前に取り込んだタスクで「📎 名前」の文字のままのものは、下のボタンで直せます（Jira から取り直しません）。</p>
    <div class="row">
      <button class="small" :disabled="s.act.busy" @click="embed(s)">付いている添付を本文に埋め込み直す</button>
    </div>
    <div class="row">
      <label class="btn primary small">CSV ファイルを選ぶ<input type="file" accept=".csv,text/csv" class="hidden" @change="pick(s, event)"></label>
      <span class="small">{{ s.fileName }}</span>
      <span v-if="isJira(s)" class="badge cat-in_progress">Jira の書き出し</span>
      <span class="grow"></span>
      <a href="#" class="small" @click.prevent="template()">見本の CSV</a>
    </div>
    <template v-if="loaded(s)">
      <h3>列の対応（{{ count(s) }} 行）</h3>
      <div class="maps">
        <div v-for="t in targets" class="field"><span>{{ t._2 }}</span>
          <Combo :live="Some(headerOpts(s))" :shows="Some(s.mapping.mapC(_.getOrElse(t._1, &quot;&quot;)))" clearLabel="（使わない）" :small="true"
            :onChange="v => setMap(s, t._1, v)" />
        </div>
      </div>
      <template v-if="peopleList(s).mapC(_.nonEmpty)">
        <h3>人の対応</h3>
        <p class="muted small">担当者・報告者・コメントの作成者を、このプロジェクトのメンバーに対応付けます。同じ名前のメンバーがいれば、最初からその人にしてあります。
          「（空にする）」の人は、担当者・報告者を空にし、コメントは取り込んだ人の名前で作って先頭に元の作成者を書きます。
          「（ユーザ）」はヘルプデスクの問い合わせをする人で、報告者・コメントの作成者にはなりますが、担当者は空にします。
          ここにいない人は「（名前を入れて作る）」を選ぶと、入れた名前でログインできない（無効な）利用者を作り、担当者・報告者・コメントの作成者にします
          （画面では「名前（無効）」と出ます。同じ名前で作った人がいれば、その人を使います）。</p>
        <div class="maps">
          <div v-for="n in peopleList(s)" class="field"><span>{{ n }}</span>
            <Combo :live="Some(memberOpts(s))" :shows="Some(personShows(s, n))" clearLabel="（空にする）" :small="true"
              :onChange="v => s.people := s.people.v.updated(n, v)" />
            <input v-if="personShows(s, n).mapC(_ == NewPerson)" type="text" class="small" maxlength="100" placeholder="作る人の名前"
              :value="newName(s, n)" @input="s.newNames := s.newNames.v.updated(n, Dom.value(event))">
          </div>
        </div>
      </template>
      <p v-if="linkCount(s).mapC(_ > 0)" class="muted small">課題リンクの列 {{ linkCount(s) }} 個を、タスクのリンクとして取り込みます。</p>
      <div class="row">
        <label class="small"><input type="checkbox" v-model="s.keepKey"> 元の課題キーをカスタムフィールドに残す</label>
        <input v-if="s.keepKey" type="text" class="small" v-model="s.keyField" placeholder="フィールドの名前">
      </div>
      <div class="row">
        <label class="small"><input type="checkbox" v-model="s.keepNumbers"> 元の課題キーの番号をそのままタスクの番号にする（{{ projectKey }}-117 → {{ projectKey }}-117）</label>
      </div>
      <p v-if="s.keepNumbers" class="muted small">課題キーが「{{ projectKey }}-番号」の行を、その番号で作ります（欠番は空けたまま。次に作るタスクは、いちばん大きい番号の次）。
        番号が読めない行・すでにあるタスクと番号がぶつかる行は取り込みません（「確認」で分かります）。削除したタスクの番号は使えます。</p>
      <p v-if="s.keepKey" class="muted small">この名前のテキストのフィールドに、課題キー（「課題キー」の列。なければ「元のID」が課題キーの形のとき）を入れます。フィールドがなければ作ります（プロジェクトの管理者だけ）。</p>
      <template v-if="hasAttach(s)">
        <h3>添付ファイル（Jira から取る）</h3>
        <p class="muted small">添付ファイルは、Jira にログインしないと取れないため、Jira の API トークンを使ってサーバーが取りに行きます。
          Jira Cloud はメールアドレスと API トークン（Atlassian のアカウントの「セキュリティ → API トークン」で作れます）、
          Jira Server・Data Center はメールアドレスを空にして個人用アクセストークンを入れてください。
          トークンは取り込みの間だけ使い、保存しません。送るのは、このサイトの URL の添付ファイルだけです。入れなければ添付ファイルは取り込みません。</p>
        <div class="row">
          <input type="url" class="small grow" v-model="s.jiraSite" placeholder="https://example.atlassian.net">
          <input type="email" class="small" v-model="s.jiraEmail" placeholder="メールアドレス" autocomplete="off">
          <input type="password" class="small" v-model="s.jiraToken" placeholder="API トークン" autocomplete="new-password">
        </div>
      </template>
      <h3>先頭の行</h3>
      <div class="table-wrap">
        <table class="list"><thead><tr><th>ID</th><th>タイトル</th><th>ステータス</th><th>担当者</th><th>ラベル</th><th>期日</th><th>親</th></tr></thead>
          <tbody><tr v-for="r in preview(s)">
            <td class="key">{{ r.ref.getOrElse("") }}</td><td>{{ r.title }}</td><td>{{ r.status.getOrElse("") }}</td><td>{{ r.assignee.getOrElse("") }}</td>
            <td class="small">{{ r.labels.mkString(", ") }}</td><td class="small">{{ r.dueDate.getOrElse("") }}</td><td class="key">{{ r.parentRef.getOrElse("") }}</td>
          </tr></tbody>
        </table>
      </div>
      <div class="row acts">
        <button :disabled="s.act.busy" @click="run(s, true)">確認する（まだ作らない）</button>
        <button class="primary" :disabled="s.act.busy" @click="run(s, false)">取り込む</button>
        <span v-if="s.act.busy" class="muted small">処理中…</span>
      </div>
      <div v-if="s.result.mapC(_.isDefined)" class="panel">
        <b>{{ resultTitle(s) }}</b>
        <ul v-if="warnings(s).mapC(_.nonEmpty)" class="small warn"><li v-for="w in warnings(s)">{{ w }}</li></ul>
      </div>
    </template>
  </section>
</template>

<style scoped>
.maps { display: grid; grid-template-columns: repeat(auto-fill, minmax(200px, 1fr)); gap: 0 .8rem; }
.acts { margin: .8rem 0; }
.warn { max-height: 240px; overflow-y: auto; margin: .4rem 0 0; padding-left: 1.2rem; color: var(--warn); }
</style>
