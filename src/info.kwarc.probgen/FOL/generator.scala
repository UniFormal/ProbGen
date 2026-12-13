package info.kwarc.probgen

/** A fixed example for developing the FOL questions before adding randomness. */
object FOLGenerator extends ProblemGenerator[FOLProblem] {
  def make(): FOLProblem = {
    // c is an individual constant (a function symbol with arity 0),
    // f is a unary function symbol, and p is a binary predicate symbol.
    val sig = FOLSignature(List(
      FOLSym("c", 0, predicate = false),
      FOLSym("f", 1, predicate = false),
      FOLSym("p", 2, predicate = true)
    ))

    // D = {0, 1, 2, 3, 4}
    // I(c) = 0
    // I(f)(x) = (x + 1) mod 5, so f cycles through D.
    // I(p)(x,y) is true exactly when y = (x + 1) mod 5.
    // Interpretation bodies use concrete arithmetic; the formula below
    // uses abstract symbols whose meanings are supplied by this model.
    val successor = Mod(Plus(Var("x"), DInt(1)), DInt(5))
    val mod = FOLFiniteModel(5, List(
      FOLSymIntp("c", Nil, DInt(0)),
      FOLSymIntp("f", List("x"), successor),
      FOLSymIntp("p", List("x", "y"), Equals(Var("y"), successor))
    ))

    val c = AbstractFunSym("c")()
    val f = AbstractFunSym("f")
    val p = AbstractPredSym("p")

    // A = forall x. p(x, f(x)), which is true in this model.
    val form = QuantifiedForm(true, "x", AbstractDomain, p(Var("x"), f(Var("x"))))
    // The closed term f(f(c)) evaluates to 2.
    val term = f(f(c))

    FOL.wfs(sig)
    FOL.wfm(sig, mod)
    FOL.wff(sig, Nil, form)
    FOL.wft(sig, Nil, term)

    FOLProblem(sig, mod, form, term)
  }
}
