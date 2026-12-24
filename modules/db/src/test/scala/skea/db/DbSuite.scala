package skea.db

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import sbirds.db.{Database, DbConfig}

import java.sql.{Connection, DriverManager}
import scala.concurrent.Future

/**
 * DB を使うテストの共通部分（sbirds.testkit.DbSuite の上に、前回までのテストのデータを消す処理を足す）。
 * TEST_DATABASE_URL がなければ飛ばす（例: jdbc:postgresql://localhost:54339/skea_test）。
 */
abstract class DbSuite extends sbirds.testkit.DbSuite("skea") {
  override protected def migrate(c: DbConfig): IO[Int] = DbSuite.prepare(c)
}

object DbSuite {

  /** テスト中の印に使う advisory lock の番号（DB ごと。ほかと重ならなければ何でもよい）. */
  private val LockKey = 7_365_610_001L

  /** 用意は JVM（モジュールのテスト）で 1 回だけ行う. */
  private var prepared: Option[Future[Int]] = None

  private def prepare(c: DbConfig): IO[Int] =
    IO.fromFuture(IO(synchronized {
      prepared.getOrElse {
        val f = (IO.blocking(cleanIfUnused(c)) *> Database.migrate(c)).unsafeToFuture()
        prepared = Some(f)
        f
      }
    }))

  /**
   * 前回までのテストのデータを消す（溜まると、プロジェクトの並び順のキーが長くなりすぎてテストが止まる）.
   * 消すのは、名前が _test で終わる DB を、ほかに誰も使っていないときだけ.
   * 同時に流れているテストのデータを消さないよう、テスト中は共有のロックを持ち続け（接続は JVM の終わりに切れる）、
   * 消すあいだは排他のロックを取る.
   */
  private def cleanIfUnused(c: DbConfig): Unit =
    if c.url.matches(".*/[\\w-]+_test(\\?.*)?$") then {
      val con = DriverManager.getConnection(c.url, c.user, c.password)
      val alone = ask(con, s"select pg_try_advisory_lock($LockKey)")
      if alone then {
        val unused = ask(
          con,
          "select not exists (select 1 from pg_stat_activity where datname = current_database() and pid <> pg_backend_pid())"
        )
        if unused then { val _ = Database.flyway(c).cleanDisabled(false).load().clean() }
      }
      run(con, s"select pg_advisory_lock_shared($LockKey)")
      if alone then run(con, s"select pg_advisory_unlock($LockKey)")
    }

  private def ask(con: Connection, sql: String): Boolean = {
    val st = con.createStatement()
    try {
      val rs = st.executeQuery(sql)
      rs.next() && rs.getBoolean(1)
    } finally st.close()
  }

  private def run(con: Connection, sql: String): Unit = {
    val st = con.createStatement()
    try { val _ = st.execute(sql) }
    finally st.close()
  }
}
