package info.kwarc.probgen

import SText.*

/**
  * Preconditions: wfs(sig), wfm(sig,mod), wff(sig,Nil,form).
  * The interpretation expression in `term` must be a closed term or formula.
  */
case class FOLProblem(sig: FOLSignature, mod: FOLFiniteModel, form: Expr, term: Expr) extends Problem[FOLProblem] {
  def intro(): SText = {
    val symbols = sig.syms.map { sym =>
      val name = Var(sym.name)
      if (!sym.predicate && sym.arity == 0) x"$name: an individual constant."
      else {
        val kind = if (sym.predicate) "predicate" else "function"
        x"$name: a ${sym.arity.toString}-ary $kind symbol."
      }
    }
    val universe = FinSet(mod.universe.map(DInt(_))*)
    val interpretations = mod.intps.map { intp =>
      val symbolI = Var("I")(Var(intp.name))
      val lhs = if (intp.vars.isEmpty) symbolI else symbolI(intp.vars.map(Var(_))*)
      if (sig.syms.find(_.name == intp.name).get.predicate)
        x"$lhs is true exactly when ${intp.body}."
      else x"${Equals(lhs, intp.body)}."
    }

    SSnippet(List(
      x"Consider the following signature of first-order logic with equality:",
      SItemize(symbols*),
      x"The following finite model has universe ${Equals(Var("D"), universe)} and interpretation ${Var("I")}:",
      SItemize(interpretations*),
      x"The interpretation arguments range over ${Var("D")}."
    ))
  }

  // Use ordinary application notation for abstract symbols in HTML and LaTeX.
  private def displayExpression(expr: Expr): Expr = expr match {
    case OperApply(AbstractFunSym(name), args) =>
      if (args.isEmpty) Var(name) else Var(name)(args.map(displayExpression)*)
    case OperApply(AbstractPredSym(name), args) =>
      if (args.isEmpty) Var(name) else Var(name)(args.map(displayExpression)*)
    case OperApply(op, args) => OperApply(op, args.map(displayExpression))
    case q: QuantifiedForm => q.copy(body = displayExpression(q.body))
    case other => other
  }

  object GiveFormula extends Subproblem("giveform",2,3) {
    override def answerHint = "forall x. ..., exists x. ..., and, or, not, ->, ="
    def question() =
      x"Give a closed, well-formed formula that uses all symbols of the signature." +
        x" Write quantifiers as 'forall x.' or 'exists x.' and connectives as 'not', 'and', 'or', '->'." +
        x" Use '=' for equality. A quantifier's scope extends to the end of the enclosing parentheses or the answer."
    def solution() = x"One possible formula is ${displayExpression(form)}."
    override def grader = Some(input => Grader.onParsed(FOLParser.parseFormula(input, sig)) { formula =>
      try {
        FOL.wff(sig, Nil, formula)
        val missing = sig.names.filterNot(FOL.usedSymbols(formula).contains)
        if (missing.nonEmpty)
          PartiallyCorrect(0.5, s"The formula is well formed, but it does not use: ${Html.codeList(missing)}.")
        else Correct()
      } catch { case FOL.Illformed(msg) => Incorrect(Html.esc(msg)) }
    })
  }

  object GiveModel extends Subproblem("givemod",2,3) {
    def question() = x"Give a model for that signature in which the formula ... is true" // this.form
    def solution() = x"E.g., ..."
    override def checkSolution(s: String) = {
      val mod = ??? /// parse s
      try {FOL.wfm(sig,mod)}
      catch {case FOL.Illformed(msg) => Incorrect(msg)}
      val b = FOL.interpret(mod, Context(), form).asBool
      if (b) Correct() else PartiallyCorrect(0.5, "the formula is not true")
    }
  }

  object InterpretTerm extends Subproblem("interpret",2,3) {
    val termI = {
      term match {
        case Var(_) | OperApply(AbstractFunSym(_), _) => FOL.wft(sig, Nil, term)
        case _ => FOL.wff(sig, Nil, term)
      }
      FOL.interpret(mod, Context(), term)
    }

    override def answerHint = "an integer, true, or false"
    def question() = x"Using the model above, give the interpretation of ${displayExpression(term)}."
    def solution() = x"The interpretation of ${displayExpression(term)} is $termI."
    override def checkSolution(s: String): CheckResult = {
      val answer = s.trim.toLowerCase match {
        case "true" => Some(DBool(true))
        case "false" => Some(DBool(false))
        case _ => s.trim.toIntOption.map(DInt(_))
      }
      answer match {
        case None => MalformedInput("Enter a single integer, true, or false.")
        case Some(value) =>
          if (value == termI) Correct()
          else Incorrect("This value does not match the expression's interpretation in the given model.")
      }
    }
  }

  GroupConstraint(1, 1, GiveFormula)
  GroupConstraint(1, 1, InterpretTerm)
}
