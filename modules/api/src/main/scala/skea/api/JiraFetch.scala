package skea.api

import sbirds.shared.AppError

import cats.effect.*
import fs2.io.file.Files
import org.http4s.*
import org.http4s.client.Client
import org.http4s.headers.Authorization
import skea.core.*
import skea.shared.*

/**
 * 取り込みで、Jira の添付ファイルを取る. 認証は取り込みのたびに受け取り、保存しない.
 * 認証を送るのは、指定した Jira のサイトと同じホスト・スキームの URL だけ（CSV に別のホストの URL があっても送らない）.
 * Jira Cloud の …/secure/attachment/<ID>/<名前>・…/rest/api/3/attachment/content/<ID>（日本語の画面の書き出しはこちら）は、
 * REST API（/rest/api/3/attachment/content/<ID>?redirect=false）で取る
 * （redirect=false を付けないと別のホストへ転送され、中身の空の応答になるため）. 中身が空なら取れなかったことにする.
 */
final class JiraFetch(http: Client[IO], maxBytes: Long) {

  private val AttachmentId = """/(?:secure/attachment|rest/api/[23]/attachment/content)/(\d+)(?:/|$)""".r

  /** 認証の確認（サイトの URL が http・https で、トークンがある）. */
  def site(auth: JiraAuth): Either[AppError, Uri] =
    Uri.fromString(auth.site.trim.stripSuffix("/")).toOption
      .filter(u => u.scheme.exists(s => s == Uri.Scheme.https || s == Uri.Scheme.http) && u.host.isDefined)
      .filter(_ => auth.token.trim.nonEmpty)
      .toRight(AppError(ErrorCode.ImportJiraAuth))

  private def host(u: Uri): Option[String] = u.host.map(_.value.toLowerCase)

  /** 添付ファイルを一時ファイルに取り、f に渡す. 取れなければ理由. */
  def fetch[A](auth: JiraAuth, site: Uri, url: String, name: String)(f: Upload => IO[A]): IO[Either[String, A]] =
    Uri.fromString(url.trim).toOption match {
      case None => IO.pure(Left("URL を読めません"))
      case Some(u) if u.scheme != site.scheme || host(u) != host(site) || u.port != site.port =>
        IO.pure(Left("Jira のサイトと違うホストのため取りません"))
      case Some(u) =>
        val target = AttachmentId.findFirstMatchIn(u.path.renderString) match {
          case Some(m) if host(site).exists(_.endsWith(".atlassian.net")) =>
            site.withPath(Uri.Path.unsafeFromString(s"/rest/api/3/attachment/content/${m.group(1)}"))
              .withQueryParam("redirect", "false")
          case _ => u
        }
        val cred = auth.email.map(_.trim).filter(_.nonEmpty)
          .fold(Authorization(Credentials.Token(AuthScheme.Bearer, auth.token.trim)))(e =>
            Authorization(BasicCredentials(e, auth.token.trim))
          )
        val fileName = name.trim.replaceAll("[\\\\/\\r\\n]", "_").take(200) match {
          case "" => "file"
          case n => n
        }
        Files[IO].tempFile.use { tmp =>
          http.run(Request[IO](Method.GET, target).putHeaders(cred)).use { resp =>
            if !resp.status.isSuccess then IO.pure(Left(s"取れませんでした（${resp.status.code}）"))
            else
              resp.body.take(maxBytes + 1).through(Files[IO].writeAll(tmp)).compile.drain *>
                Files[IO].size(tmp).flatMap { size =>
                  if size > maxBytes then IO.pure(Left(s"大きすぎます（上限 ${math.max(1, maxBytes / 1024 / 1024)}MB）"))
                  else if size == 0 then IO.pure(Left("中身が空でした"))
                  else {
                    val ct = resp.contentType.map(c => s"${c.mediaType.mainType}/${c.mediaType.subType}")
                      .getOrElse("application/octet-stream")
                    f(Upload(fileName, ct, tmp, size)).map(Right(_))
                  }
                }
          }
        }.handleError {
          case r: sbirds.net.NetGuard.Rejected => Left(s"取れませんでした（${NetGuard.message(r)}）")
          // ウイルスが見つかったときなど、利用者に見せてよい理由のもの
          case e: sbirds.shared.AppError => Left(e.message)
          // 例外の文（内部のアドレスなどを含みうる）は返さず、種類だけを知らせる
          case e => Left(s"取れませんでした（${e.getClass.getSimpleName}）")
        }
    }
}
