package skea.api

import skea.shared.*

/** 全体ボードの列: 各プロジェクトのステータスを名前でまとめ、並びをできるだけ残す. */
class CrossColumnsSpec extends munit.FunSuite {
  private def sts(names: String*) = names.toList.map(n => CrossStatusDto(n, "todo", "#000"))
  private def names(ps: List[CrossStatusDto]*) = CrossBoard.columns(ps.toList).map(_.name)

  test("同じ名前は 1 つの列にまとめ、無い列はそのプロジェクトの直前の列の後ろに入れる") {
    assertEquals(
      names(sts("作業前", "進行中", "完了"), sts("作業前", "レビュー", "進行中", "完了"), sts("受付", "作業前", "完了")),
      List("受付", "作業前", "レビュー", "進行中", "完了")
    )
  }

  test("名前は前後の空白と英字の大小を問わない（最初に出てきた名前を使う）") {
    assertEquals(names(sts("To Do", "Done"), sts(" to do ", "QA", "DONE")), List("To Do", "QA", "Done"))
  }

  test("順が食い違うときは前のプロジェクトの並びを保つ") {
    assertEquals(names(sts("A", "B", "C"), sts("C", "B", "D")), List("A", "B", "C", "D"))
  }
}
