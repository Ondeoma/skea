package skea.shared

import io.circe.{Decoder, Encoder}
import io.circe.derivation.{Configuration, ConfiguredDecoder}

import java.util.UUID

/**
 * 作成フォーム（task）と、窓口の新しい問い合わせ（help）の項目の並び. 空なら既定の並び.
 * helpExtras は窓口のフォームにも出す標準の項目（FormLayout.helpOptional のうち. 優先度・期日）.
 */
final case class FormLayoutDto(task: List[String] = Nil, help: List[String] = Nil, helpExtras: List[String] = Nil)
  derives Encoder.AsObject
object FormLayoutDto {
  // 前に保存した並び（helpExtras が無い）も読めるように、省いたキーは既定値にする
  private given Configuration = Configuration.default.withDefaults
  given Decoder[FormLayoutDto] = ConfiguredDecoder.derived[FormLayoutDto]
}

/**
 * フォームの項目の並び. 項目は標準の項目のキーか、カスタムフィールドの "field:<ID>".
 * 作成フォームでは More（詳細の区切り）より後ろを「▸ 詳細」で畳む.
 * 保存した並びにない項目（あとで作ったフィールドなど）は、既定の順で末尾に足す.
 */
object FormLayout {
  val More = "more"
  private val FieldPrefix = "field:"

  /** 作成フォームの既定の並び（カスタムフィールドは末尾. つまり「詳細」の中）. */
  val taskStandard: List[String] =
    List("title", "type", "priority", "status", "assignee", "sprint", "due", "description", More, "start", "labels")

  /** 窓口の新しい問い合わせの既定の並び（カスタムフィールドは末尾）. */
  val helpStandard: List[String] = List("title", "description")

  /** 設定で窓口のフォームにも出せる標準の項目. */
  val helpOptional: List[String] = List("priority", "due")

  /** 1 つの並びに置ける項目の数の上限. */
  val MaxItems = 300

  def field(id: UUID): String = FieldPrefix + id

  def fieldId(k: String): Option[UUID] =
    Option.when(k.startsWith(FieldPrefix))(k.drop(FieldPrefix.length)).flatMap(x =>
      scala.util.Try(UUID.fromString(x)).toOption
    )

  /** 保存した並び（知らない・なくなった項目は除く）の後ろに、並びにない項目を既定の順で足す. */
  def resolve(saved: List[String], all: List[String]): List[String] = {
    val kept = saved.distinct.filter(all.contains)
    kept ++ all.filterNot(kept.contains)
  }

  /** 作成フォームの並び（fields はプロジェクトのカスタムフィールド）. */
  def task(saved: List[String], fields: List[CustomFieldDto]): List[String] =
    resolve(saved, taskStandard ++ fields.map(f => field(f.id)))

  /** 窓口の新しい問い合わせの並び（fields は窓口のフォームに出すカスタムフィールド）. */
  def help(saved: List[String], fields: List[CustomFieldDto], extras: List[String] = Nil): List[String] =
    resolve(saved, helpStandard ++ helpOptional.filter(extras.contains) ++ fields.map(f => field(f.id)))

  /** 設定の画面に出す名前（help なら窓口の呼び方）. */
  def label(k: String, fields: List[CustomFieldDto], help: Boolean): String = k match {
    case "title" => if help then "件名" else "タイトル"
    case "description" => if help then "内容" else "説明"
    case "type" => "種類"
    case "priority" => "優先度"
    case "status" => "ステータス"
    case "assignee" => "担当者"
    case "sprint" => "スプリント"
    case "due" => if help then "希望の期日" else "期日"
    case "start" => "開始日"
    case "labels" => "ラベル"
    case More => "―― ここから下は「▸ 詳細」で畳む ――"
    case _ => fieldId(k).flatMap(id => fields.find(_.id == id)).map(f => s"${f.name}（カスタムフィールド）").getOrElse(k)
  }
}
