package skea.db

import java.util.UUID

/** 全体ボードの並び順の決め方（前後の間に入れる・入れられなければ振り直す）. */
class CrossBoardPlanSpec extends munit.FunSuite {

  private val ids = List.fill(4)(UUID.randomUUID())
  private val List(a, b, c, d) = ids: @unchecked

  /** 計画を当てた後の並び（値の順. 値の無いものは下）. */
  private def after(ranks: Map[UUID, Option[String]], order: List[UUID], moved: UUID): List[UUID] = {
    val m = ranks ++ CrossBoardStore.plan(order, moved, ranks).map((id, r) => id -> Some(r))
    order.sortBy(id => m(id).fold((1, ""))(r => (0, r)))
  }

  test("前後に値があれば、動かしたカードだけを間に入れる") {
    val ranks = Map(a -> Some("a"), b -> Some("b"), c -> Some("c"), d -> Some("d"))
    val order = List(a, d, b, c)
    assertEquals(CrossBoardStore.plan(order, d, ranks).map(_._1), List(d))
    assertEquals(after(ranks, order, d), order)
  }

  test("先頭・末尾に動かしても、動かしたカードだけを書く") {
    val ranks = Map(a -> Some("a"), b -> Some("b"), c -> Some("c"))
    assertEquals(after(ranks, List(c, a, b), c), List(c, a, b))
    assertEquals(after(ranks, List(b, c, a), a), List(b, c, a))
    assertEquals(CrossBoardStore.plan(List(c, a, b), c, ranks).size, 1)
  }

  test("前後に値が無い・順が逆なら、列の全部を振り直す") {
    val none = Map(a -> None, b -> None, c -> None)
    assertEquals(CrossBoardStore.plan(List(b, a, c), a, none).map(_._1), List(b, a, c))
    assertEquals(after(none, List(b, a, c), a), List(b, a, c))
    val reversed = Map(a -> Some("c"), b -> Some("a"), c -> Some("b"))
    assertEquals(after(reversed, List(a, d, b, c), d), List(a, d, b, c))
  }

  test("振り直す値は増えていき、末尾が 0 でない") {
    val vs = CrossBoardStore.spread(1000)
    assertEquals(vs, vs.sorted)
    assertEquals(vs.distinct.size, 1000)
    assert(vs.forall(v => !v.endsWith("0") && v.length == 4))
  }

  test("動かしたカードが並びに無ければ何もしない") {
    assertEquals(CrossBoardStore.plan(List(a, b), c, Map.empty), Nil)
  }
}
