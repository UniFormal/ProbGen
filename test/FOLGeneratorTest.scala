package info.kwarc.probgen

import org.scalatest.funsuite.AnyFunSuite

class FOLGeneratorTest extends AnyFunSuite {
  test("the fixed example satisfies its formula and has an evaluable closed term") {
    val problem = FOLGenerator.make()

    assert(FOL.interpret(problem.mod, Context(), problem.form).asBool)
    assert(FOL.interpret(problem.mod, Context(), problem.term) == DInt(2))

    // Check the wrap-around case as well as the term's ordinary successor steps.
    val f = AbstractFunSym("f")
    val p = AbstractPredSym("p")
    val assignment = Context()("x" -> 4)("y" -> 0)
    assert(FOL.interpret(problem.mod, assignment, f(Var("x"))) == DInt(0))
    assert(FOL.interpret(problem.mod, assignment, p(Var("x"), Var("y"))).asBool)
  }
}
