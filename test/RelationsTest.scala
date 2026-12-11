package info.kwarc.probgen

import org.scalatest.funsuite.AnyFunSuite
import Relations.Rel
import RelProperty.*

class RelationsTest extends AnyFunSuite {

  private def fresh(): RelationsProblem = { val p = RelationsProblemGenerator.make(); p.chooseSubproblems(); p }
  private def typed(r: Iterable[(Any, Any)]) = r.map((x, y) => s"($x, $y)").mkString("{", ", ", "}")
  private val runs = 40
  private val a3 = List(0, 1, 2)

  test("the properties agree with their definitions") {
    val a = List(1, 2, 3)
    for (r <- Relations.on(a)) {
      def in(x: Int, y: Int) = r((x, y))
      assert(Reflexive.holds(a, r) == a.forall(x => in(x, x)))
      assert(Irreflexive.holds(a, r) == a.forall(x => !in(x, x)))
      assert(Symmetric.holds(a, r) == (for (x <- a; y <- a) yield !in(x, y) || in(y, x)).forall(identity))
      assert(Antisymmetric.holds(a, r) == (for (x <- a; y <- a) yield !(in(x, y) && in(y, x)) || x == y).forall(identity))
      assert(Transitive.holds(a, r) == (for (x <- a; y <- a; z <- a) yield !(in(x, y) && in(y, z)) || in(x, z)).forall(identity))
    }
    assert(Relations.on(a).count(Transitive.holds(a, _)) == 171)
    assert(Relations.on(a).count(RelProperty.isEquivalence(a, _)) == 5)
    assert(Relations.on(a).count(RelProperty.isPartialOrder(a, _)) == 19)
  }

  test("composition applies R first") {
    assert(Relations.compose(Set((2, 3)), Set((1, 2))) == Set((1, 3)))
    assert(Relations.compose(Set((1, 2)), Set((2, 3))) == Set())
  }

  test("the closure table: every yes holds on a 3-element set, every no has a counterexample there") {
    for (p <- RelProperty.values; op <- RelOperation.all) {
      val withP = Relations.on(a3).filter(p.holds(a3, _))
      val seconds = if (op.unary) List(Set.empty: Rel) else withP
      val holds = withP.forall(r => seconds.forall(s => p.holds(a3, op.compute(a3, r, s))))
      assert(RelOperation.preserves((p, op.name)) == holds, s"$p under ${op.name}")
    }
  }

  test("every question renders as HTML and as TeX") {
    for (_ <- 1 to runs) {
      val p = fresh()
      val sp = p.toSTeX(p.chooseSubproblems())
      val tex = sp.toString
      assert(!tex.contains("???"))
      assert(tex.contains("\\usemodule[smglom/sets]{mod?relation}"))
      sp.toHTML
    }
  }

  test("properties: the right boxes are correct, flipping one is not") {
    for (_ <- 1 to runs) {
      val q = fresh().properties
      val a = List(1, 2, 3)
      val right = List(Reflexive, Symmetric, Antisymmetric, Transitive).map(_.holds(a, q.r)) ++
        List(RelProperty.isEquivalence(a, q.r), RelProperty.isPartialOrder(a, q.r))
      def tf(bs: List[Boolean]) = bs.map(b => if (b) "T" else "F").mkString(", ")
      assert(q.check(tf(right)) == Correct())
      assert(q.check(tf(!right.head :: right.tail)) != Correct())
    }
  }

  test("operation: composition and converse") {
    for (_ <- 1 to runs) {
      val q = fresh().operation
      val result = if (q.op.unary) Relations.converse(q.r) else Relations.compose(q.s, q.r)
      assert(q.check(typed(result)) == Correct())
      assert(q.check(typed(result.toList.reverse)) == Correct())
      if (!q.op.unary && Relations.compose(q.r, q.s) != result) assert(q.check(typed(Relations.compose(q.r, q.s))) != Correct())
    }
  }

  test("give a relation: any witness is accepted, others are told what is wrong") {
    for (_ <- 1 to runs) {
      val q = fresh().giveRelation
      val a = List(1, 2, 3)
      val (fits, others) = Relations.on(a).partition(r => q.wanted.forall(_.holds(a, r)) && !q.unwanted.holds(a, r))
      for (r <- Generator.chooseSome(fits, 1, 3, true)) assert(q.check(typed(r)) == Correct())
      val wrong = Generator.choose(others)
      q.check(if (wrong.isEmpty) "{}" else typed(wrong)) match {
        case Incorrect(h) => assert(h.startsWith("It is"))
        case PartiallyCorrect(_, h) => assert(h.startsWith("It is"))
        case other => fail(s"$wrong: $other")
      }
    }
    val q = fresh().giveRelation
    assert(q.check("{(1, 4)}").isInstanceOf[MalformedInput])
    assert(q.check("{1, 2}").isInstanceOf[MalformedInput])
  }

  test("a relation that misses a property is told the pair") {
    val q = fresh().giveRelation
    q.wanted = List(Transitive); q.unwanted = Symmetric
    assert(q.check("{(1, 2), (2, 3)}") == PartiallyCorrect(0.5,
      "It is not transitive: <code>(1, 2)</code> and <code>(2, 3)</code> are in it, but <code>(1, 3)</code> is not."))
  }

  test("give a function: checked for being a function and for the two properties") {
    for (_ <- 1 to runs) {
      val q = fresh().giveFunction
      val example = q.dom.map(x => (x, if (q.injective) q.cod(x - 1) else q.cod(Math.min(x - 1, if (q.surjective) q.cod.length - 1 else 0))))
      assert(q.check(typed(example)) == Correct())
      assert(q.check(typed(example.tail)).isInstanceOf[Incorrect]) // not total
      assert(q.check(typed(example :+ (1, "z"))).isInstanceOf[Incorrect])
    }
    val q = fresh().giveFunction
    q.injective = true; q.surjective = false; q.dom = List(1, 2); q.cod = List("a", "b", "c")
    assert(q.check("{(1, a), (2, a)}") == PartiallyCorrect(0.5, "It is not injective: f(1) = f(2) = a."))
    assert(q.check("{(1, a), (1, b), (2, c)}") == Incorrect("That is not a function from <i>A</i> to <i>B</i>: 1 is paired with a and b."))
  }

  test("quotient set: sets of sets in any order") {
    for (_ <- 1 to runs) {
      val q = fresh().quotient
      val classes = Relations.classes(q.elements, q.r).toList.map(_.toList.sorted)
      def typedSets(cs: List[List[Int]]) = cs.map(_.mkString("{", ", ", "}")).mkString("{", ", ", "}")
      assert(classes.length >= 2 && classes.length < q.elements.length)
      assert(q.check(typedSets(classes)) == Correct())
      assert(q.check(typedSets(classes.reverse.map(_.reverse))) == Correct())
      assert(q.check(typedSets(classes.tail)).isInstanceOf[PartiallyCorrect])
      if (q.k > 0) assert(classes.forall(c => c.map(_ % q.k).distinct.length == 1))
    }
  }

  test("closure: true and false statements are mixed") {
    for (_ <- 1 to runs) {
      val q = fresh().closure
      val truths = q.statements.map((p, op) => RelOperation.preserves((p, op.name)))
      assert(truths.distinct.length == 2)
      assert(q.check(truths.map(b => if (b) "T" else "F").mkString(",")) == Correct())
    }
  }
}
