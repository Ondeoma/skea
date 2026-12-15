package skea.api

import cats.effect.*
import cats.syntax.all.*
import org.http4s.Uri
import org.http4s.client.Client
import sbirds.http.Env
import sbirds.net.NetGuard.{Allow, Policy, Rejected}
import sbirds.observe.Log
import skea.core.ErrorCode

import scala.concurrent.duration.*

/**
 * 利用者が設定した URL へサーバーから送る前の確認（SSRF 対策. 判定は sbirds.net.NetGuard）。
 * 名前解決したアドレスが loopback・link-local（クラウドのメタデータを含む）・プライベート・ULA などなら拒否する。
 * 社内のサーバーへ送りたいときは OUTBOUND_ALLOW_HOSTS（カンマ区切りのホスト名）か、OUTBOUND_ALLOW_PRIVATE=true で許可する
 * （OUTBOUND_ALLOW_PRIVATE でも loopback・link-local は許可しない）。
 */
object NetGuard {

  val policy: Policy = Policy(
    if Env.enabled("OUTBOUND_ALLOW_PRIVATE") then Allow.Private else Allow.PublicOnly,
    Env.list("OUTBOUND_ALLOW_HOSTS").map(_.toLowerCase).toSet
  )

  /** 断った理由の文言（利用者に返すので、宛先のホスト・IP は入れない. 宛先は log でログにだけ出す）。 */
  def message(r: Rejected): String = r match {
    case Rejected.Internal(_) => ErrorCode.OutboundRejected.message
    case other => other.message
  }

  /** 宛先で断ったとき（内部のアドレス・名前解決できない）は、宛先のホストも入れてログに出す。 */
  def log(r: Rejected): IO[Unit] = r match {
    case Rejected.Internal(_) | Rejected.Unresolvable(_) => Log.report(ErrorCode.OutboundRejected, r.detail)
    case _ => IO.unit
  }

  /** 送ってよい URL か（http・https で、宛先が内部のアドレスでない）。 */
  def check(uri: Uri): IO[Either[String, Unit]] = explained(sbirds.net.NetGuard.check(uri, policy))

  def check(url: String): IO[Either[String, Unit]] = explained(sbirds.net.NetGuard.check(url, policy))

  private def explained(r: IO[Either[Rejected, Unit]]): IO[Either[String, Unit]] =
    r.flatTap(_.left.toOption.traverse_(log)).map(_.left.map(message))

  /**
   * 利用者が設定した URL へ送る HTTP クライアント（Webhook・自動化の Web リクエスト・リポジトリの API）。
   * つなぐたびに名前を引いて確かめ、確かめた IP にそのままつなぐ（check の後で名前の向き先を変えられても内部へはつながない）。
   * リダイレクトは追わない。断ったときは Rejected で失敗する。Main で1つ作って渡す。
   */
  def client: Resource[IO, Client[IO]] = sbirds.net.NetGuard.client(policy, timeout = 30.seconds)
}
