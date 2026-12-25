package info.kwarc.probgen

import org.scalatest.funsuite.AnyFunSuite

class FOLGradingTest extends AnyFunSuite {
  private val modelSignature = FOLSignature(List(
    FOLSym("f", 1, predicate = false), FOLSym("p", 2, predicate = true)))
  private val givenSignature = FOLSignature(FOLSym("a", 0, predicate = false) :: modelSignature.syms)
  private val trueFormula = "exists x. x = a and p(x,f(x))"
  private val falseFormula = "forall x. p(x,f(a))"

  private def formula(input: String, sig: FOLSignature = givenSignature): Expr =
    FOLParser.parseFormula(input, sig).fold(message => fail(message), identity)

  private def model(input: String, sig: FOLSignature): FOLFiniteModel =
    FOLModelInput.parse(input, sig).fold(message => fail(message), identity)

  // The relation holds for x = 0 and x = 1 when the second argument is zero.
  private def interpretationProblem(): FOLProblem = FOLProblem(givenSignature,
    model("D = {0,1,2}; I(a) = 0; I(f)(x) = 0; I(p) = {(0,0), (1,0)}", givenSignature),
    formula(trueFormula))

  private def question(problem: FOLProblem, id: String): problem.Subproblem =
    problem.chooseSubproblems().find(_.id == id).getOrElse(fail(s"Missing question $id"))

  test("A1 checks closedness, symbol coverage, and truth when required") {
    val standard = interpretationProblem().GiveFormula
    val requireTrue = interpretationProblem().copy(requireTrueFormula = true).GiveFormula
    assert(standard.check(trueFormula) == Correct())
    assert(standard.check(falseFormula) == Correct())
    assert(standard.check("exists x. p(x,a)").fraction == 0.5)
    assert(standard.check("p(x,f(a))").isInstanceOf[Incorrect])
    assert(requireTrue.check(trueFormula) == Correct())
    assert(requireTrue.check(falseFormula).fraction == 0.5)
  }

  test("A2 distinguishes an integer result from a truth value") {
    val base = interpretationProblem()
    val term = AbstractFunSym("f")(AbstractFunSym("a")())
    val integer = question(base.copy(term = Some(term)), "interpret")
    val boolean = question(base.copy(term = Some(formula(falseFormula))), "interpret")
    assert(integer.check("0") == Correct())
    assert(integer.check("false").isInstanceOf[Incorrect])
    assert(boolean.check("false") == Correct())
    assert(boolean.check("0").isInstanceOf[Incorrect])
  }

  test("A3 grades one witness, all witnesses, and the empty answer") {
    val base = interpretationProblem().copy(witnessFormula = Some(formula("p(x,f(x))")))
    val one = question(base, "givewitness")
    assert(one.check("0") == Correct())
    assert(one.check("1") == Correct())
    assert(one.check("2").isInstanceOf[Incorrect])
    assert(one.check("-").isInstanceOf[Incorrect])

    val all = question(base.copy(askForAllWitnesses = true), "givewitness")
    assert(all.check("0, 1") == Correct())
    assert(all.check("{1, 0}") == Correct())
    assert(all.check("0").fraction == 0.5)
    assert(all.check("-").isInstanceOf[Incorrect])

    val impossible = formula("p(x,f(x)) and not p(x,f(x))")
    for (askForAll <- List(false, true)) {
      val empty = base.copy(witnessFormula = Some(impossible), askForAllWitnesses = askForAll)
      assert(question(empty, "givewitness").check("-") == Correct())
    }
  }

  test("B2, B3, and paired B2 grade finite models in exam notation") {
    val sig = modelSignature
    val witness = "D = {0,1}; I(f)(x) = 0; I(p) = {(0,0)}"
    val counterexample = "D = {0}; I(f)(x) = 0; I(p) = {}"
    val single = FOLProblem(sig, model(witness, sig),
      formula("(forall x. p(x,x) or p(f(x),f(x))) and (exists x. not p(x,x))", sig), showModel = false,
      counterModel = Some(model(counterexample, sig)))
    assert(single.GiveCountermodel.check(counterexample) == Correct())
    assert(single.GiveCountermodel.check(witness) == PartiallyCorrect(0.5,
      "The model is well formed and makes the formula true. It should make the formula false."))
    assert(single.GiveModel.check(witness) == Correct())
    assert(single.GiveModel.check(counterexample) == PartiallyCorrect(0.5,
      "The model is well formed and makes the formula false. It should make the formula true."))

    val pairSignature = FOLSignature(List(FOLSym("f", 1, predicate = false), FOLSym("p", 1, predicate = true)))
    val pairWitness = "D = {0,1,2}; I(f)(x) = 1; I(p) = {0,1}"
    val paired = FOLProblem(pairSignature, model(pairWitness, pairSignature),
      formula("exists x. x != f(x) and p(x) and p(f(x))", pairSignature),
      showModel = false, secondFormula = Some(formula("forall x. p(x)", pairSignature)))
    val q = question(paired, "givepairedmodel")
    assert(q.awardedPoints(q.check(pairWitness)) == 7)
    assert(q.check(pairWitness.replace("; ", "\n")) == Correct())
    assert(q.awardedPoints(q.check("D = {0,1}; I(f)(x) = 0; I(p) = {}")) == 5)
    assert(q.awardedPoints(q.check("D = {0,1,2}; I(f)(x) = 1; I(p)(x) = true")) == 5)
    assert(q.awardedPoints(q.check("D = {0,1}; I(f)(x) = 1; I(p) = {0,1}")) == 5)
    assert(q.check(pairWitness.replace("I(f)(x) = 1", "I(f)(x) = x+1")).isInstanceOf[MalformedInput])
  }

  test("generated exercises have the expected question order, nine points, and valid example models") {
    val a = List("giveform" -> 3, "interpret" -> 3, "givewitness" -> 3)
    val b = List("givesig" -> 2, "givecountermod" -> 3, "givemod" -> 4)
    val pairedB = List("givesig" -> 2, "givepairedmodel" -> 7)
    val layouts = Vector.fill(200)(FOLGenerator.make()).map { p =>
      def holds(formula: Expr, model: FOLFiniteModel): Boolean = FOL.interpret(model, Context(), formula).asBool
      val expected = if (p.showModel) {
        if (p.requireTrueFormula) assert(holds(p.form, p.mod))
        a
      } else {
        assert(holds(p.form, p.mod))
        p.secondFormula match {
          case Some(second) =>
            val usesBothKinds = p.sig.syms.exists(_.predicate) && p.sig.syms.exists(!_.predicate)
            assert(p.mod.universe == (if (usesBothKinds) List(0, 1, 2) else List(0, 1)))
            if (usesBothKinds) assert(p.sig.syms.forall(_.arity == 1))
            assert(!holds(second, p.mod))
            pairedB
          case None =>
            val counterexample = p.counterModel.getOrElse(fail("Missing generated countermodel"))
            assert(counterexample.universe == List(0))
            assert(!holds(p.form, counterexample))
            val predicates = p.sig.syms.filter(_.predicate).zipWithIndex.toMap
            for (mask <- 0 until (1 << predicates.size)) {
              val interpretations = p.sig.syms.map { sym =>
                val value = if (sym.predicate) DBool((mask & (1 << predicates(sym))) != 0) else DInt(0)
                FOLSymIntp(sym.name, List("x", "y").take(sym.arity), value)
              }
              assert(!holds(p.form, FOLFiniteModel(1, interpretations)))
            }
            b
        }
      }
      val questions = p.chooseSubproblems()
      val layout = questions.map(q => q.id -> q.pts)
      assert(layout == expected)
      assert(questions.map(_.awardedPoints(Correct())).sum == 9)
      layout
    }
    assert(layouts.toSet == Set(a, b, pairedB))
  }
}
