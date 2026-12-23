package skea.core

import skea.shared.TaskKeyText

/** タスクID（SKEA-123）。 */
object TaskKeys {

  /** 文章（コミットメッセージなど）に含まれるタスクID（重複なし、出てきた順）。 */
  def extract(text: String): List[String] =
    TaskKeyText.find(text).map(_._2).distinct

  /** "SKEA-12" を (SKEA, 12) に分ける。 */
  def parse(key: String): Option[(String, Long)] =
    key.trim.toUpperCase match {
      case s"$p-$n" if ProjectKey.valid(p) => n.toLongOption.filter(_ > 0).map(p -> _)
      case _ => None
    }
}
