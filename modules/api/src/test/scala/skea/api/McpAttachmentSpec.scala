package skea.api

import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import skea.shared.*

import java.util.{Base64, UUID}

/** MCP の add_attachment: base64 で受け取ったファイルを、REST の添付と同じ扱いで付け、コメントに貼れる。 */
class McpAttachmentSpec extends ApiDbSuite {

  private val png = Array[Byte](-119, 80, 78, 71, 13, 10, 26, 10, 1, 2, 3)

  withEnv("MCP: add_attachment で添付し、返ってきた Markdown をコメントに書くと画像になる。大きすぎる・読めない中身は断る") { env =>
    def tool(key: String, name: String, args: Json) =
      env.callKey(
        key,
        Method.POST,
        "/mcp",
        Some(Json.obj(
          "jsonrpc" -> "2.0".asJson,
          "id" -> 1.asJson,
          "method" -> "tools/call".asJson,
          "params" -> Json.obj("name" -> name.asJson, "arguments" -> args)
        ))
      ).map { r =>
        val c = r._2.hcursor.downField("result")
        (
          c.get[Boolean]("isError").getOrElse(false),
          c.downField("content").downArray.get[String]("text").getOrElse(r._2.noSpaces)
        )
      }
    for {
      a <- env.user("担当")
      (u, at) = a
      key = "A" + UUID.randomUUID().toString.filter(_.isLetterOrDigit).toUpperCase.take(8)
      pid <- env.projects.create(key, "添付", "", u.id).map(_.toOption.get)
      t <- env.post(at, s"/api/projects/$pid/tasks", CreateTaskReq("画面の比較").asJson)
        .map(_._2.as[TaskDto].toOption.get)
      k <- env.post(at, "/api/me/api-keys", CreateApiKeyReq("claude", List("read", "write"), None, Some(1)).asJson)
        .map(_._2.hcursor.get[String]("key").toOption.get)
      r <- tool(
        k,
        "add_attachment",
        Json.obj(
          "key" -> t.key.asJson,
          "name" -> "修正後.png".asJson,
          "data" -> s"data:image/png;base64,${Base64.getEncoder.encodeToString(png)}".asJson
        )
      )
      _ = assert(!r._1, r._2)
      md = r._2.linesIterator.find(_.startsWith("本文に書くときの Markdown: ")).get.stripPrefix("本文に書くときの Markdown: ")
      _ = assert(md.startsWith("![修正後.png](/api/attachments/"), md)
      list <- env.get(at, s"/api/tasks/${t.key}/attachments").map(_._2.as[List[AttachmentDto]].toOption.get)
      _ = assertEquals(
        list.map(x => (x.fileName, x.contentType, x.size)),
        List(("修正後.png", "image/png", png.length.toLong))
      )
      // 返ってきた Markdown を書いたコメントは、その添付の画像になる
      c <- tool(k, "add_comment", Json.obj("key" -> t.key.asJson, "text" -> s"修正後の画面です。\n\n$md".asJson))
      _ = assert(!c._1, c._2)
      det <- env.get(at, s"/api/tasks/${t.key}/comments")
      _ = assert(
        det._2.noSpaces.contains(s"""<img src=\\"/api/attachments/${list.head.id}"""),
        det._2.noSpaces.take(2000)
      )
      // 読めない中身・大きすぎる中身は、添付せずに断る
      bad <-
        tool(k, "add_attachment", Json.obj("key" -> t.key.asJson, "name" -> "x.png".asJson, "data" -> "***".asJson))
      _ = assert(bad._1 && bad._2.contains("base64"), bad._2)
      big = "A" * (sbirds.mcp.McpCaller.DefaultMaxFileBytes / 3 * 4 + 8)
      tooBig <-
        tool(k, "add_attachment", Json.obj("key" -> t.key.asJson, "name" -> "x.bin".asJson, "data" -> big.asJson))
      _ = assert(tooBig._1 && tooBig._2.contains("大きすぎます"), tooBig._2.take(200))
      after <- env.get(at, s"/api/tasks/${t.key}/attachments").map(_._2.as[List[AttachmentDto]].toOption.get)
      _ = assertEquals(after.size, 1)
    } yield ()
  }
}
