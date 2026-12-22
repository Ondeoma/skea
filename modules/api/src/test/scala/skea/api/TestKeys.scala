package skea.api

import scala.util.Random

/**
 * テストで作るプロジェクトのキー. テスト用の DB にはこれまでのプロジェクトが残るので、
 * 接頭辞のあとを A〜Z で 10 文字まで埋め、前に作ったキーとぶつからないようにする.
 */
object TestKeys {
  def project(prefix: String): String =
    prefix + List.fill(10 - prefix.length)(('A' + Random.nextInt(26)).toChar).mkString
}
