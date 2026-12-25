package skea.web

/** この端末で最近開いたタスク（課題の候補で上に出す）. 覚えるのはタスクID だけで、タイトルなどは出すときに引く（見られなくなったものは出ない）. */
object RecentTasks {

  private val Name = "task.recent"
  private val Max = 20

  /** 新しく開いた順. */
  def keys: List[String] = Prefs.get(Name, "").split(',').toList.filter(_.nonEmpty)

  def opened(key: String): Unit = Prefs.set(Name, (key :: keys.filterNot(_ == key)).take(Max).mkString(","))
}
