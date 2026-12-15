package skea.api

import cats.effect.IO
import munit.CatsEffectSuite
import org.http4s.Response
import org.typelevel.ci.CIString

/** 保存した画像（アイコン・カスタム絵文字）の応答の見出し。 */
class ImageResponseSpec extends CatsEffectSuite {

  private val png = Array[Byte](0x89.toByte, 'P', 'N', 'G', 13, 10, 26, 10, 0)

  private def headers(r: Response[IO]): Map[String, String] =
    r.headers.headers.map(h => h.name.toString.toLowerCase -> h.value).toMap

  test("見出しは Content-Type・Content-Length・nosniff・1 日のキャッシュ（CSP は付けない）") {
    val r = UserRoutes.imageResponse("image/png", fs2.Stream.emits(png), png.length.toLong)
    assertEquals(
      headers(r),
      Map(
        "content-type" -> "image/png",
        "content-length" -> png.length.toString,
        "x-content-type-options" -> "nosniff",
        "cache-control" -> "private, max-age=86400"
      )
    )
    assertEquals(
      UserRoutes.imageResponse(
        "text/html",
        fs2.Stream.emits(png),
        1L
      ).headers.get(CIString("Content-Type")).map(_.head.value),
      Some("image/png")
    )
    r.body.compile.toVector.map(b => assertEquals(b, png.toVector))
  }
}
