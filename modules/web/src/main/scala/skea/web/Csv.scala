package skea.web

import org.scalajs.dom

import scala.scalajs.js

/** CSV（読み書きは sbirds-lib の Csv. ここは画面での読み方・書き方と保存だけ）. */
object Csv {

  /** 空の行を飛ばして読む. */
  def parse(text: String): List[List[String]] = sbirds.shared.Csv.parseNonBlank(text)

  def quote(v: String): String = sbirds.shared.Csv.quote(v)

  /** 書き出す値（数式に見える値は先頭に ' を付け、"..." で囲む）. */
  def cell(v: String): String = sbirds.shared.Csv.quoted(v)

  /** 行（書き出した文字列）を CSV のファイルとして保存させる（表計算ソフトが UTF-8 と分かるよう BOM を付ける）. */
  def download(fileName: String, lines: List[String]): Unit =
    Dom.download(
      new dom.Blob(
        js.Array[dom.BlobPart](sbirds.shared.Csv.Bom + lines.mkString("\r\n")),
        new dom.BlobPropertyBag { `type` = "text/csv" }
      ),
      fileName
    )

}
