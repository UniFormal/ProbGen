package info.kwarc.probgen

import SText.*

/**
  * Preconditions: wfs(sig), wfm(sig,mod), wff(sig,Nil,form).
  * The interpretation expression in `term` must be a closed term or formula.
  */
case class FOLProblem(sig: FOLSignature, mod: FOLFiniteModel, form: Expr, term: Expr,
                      showModel: Boolean = true,
                      counterModel: Option[FOLFiniteModel] = None,
                      witnessFormula: Option[Expr] = None) extends Problem[FOLProblem] {
  def intro(): SText = if (!showModel)
    x"Consider the following formula of first-order logic with equality: ${displayExpression(form)}."
  else {
    SSnippet(List(
      x"Consider the following signature of first-order logic with equality:",
      SItemize(sig.syms.map(sym => x"${Var(sym.name)}: ${describeSymbolKind(sym)}.")*),
      describeModel(mod)
    ))
  }

  private def describeSymbolKind(sym: FOLSym): String = {
    val kind = if (sym.predicate) "predicate constant" else "function constant"
    s"a ${sym.arity}-ary $kind"
  }

  private def describeModel(model: FOLFiniteModel): SText = {
    val universe = FinSet(model.universe.map(DInt(_))*)
    val interpretations = model.intps.map { intp =>
      val symbolI = Var("I")(Var(intp.name))
      val lhs = if (intp.vars.isEmpty) symbolI else symbolI(intp.vars.map(Var(_))*)
      if (sig.syms.find(_.name == intp.name).get.predicate)
        x"$lhs is true exactly when ${intp.body}."
      else x"${Equals(lhs, intp.body)}."
    }

    SSnippet(List(
      x"The following finite model has universe ${Equals(Var("D"), universe)} and interpretation ${Var("I")}:",
      SItemize(interpretations*),
      x"The interpretation arguments range over ${Var("D")}."
    ))
  }

  // Use ordinary application notation for abstract symbols in HTML and LaTeX.
  private def displayExpression(expr: Expr): Expr = expr match {
    case OperApply(Neg, Seq(OperApply(Equals, Seq(left, right)))) =>
      NotEquals(displayExpression(left), displayExpression(right))
    case OperApply(AbstractFunSym(name), args) =>
      if (args.isEmpty) Var(name) else Var(name)(args.map(displayExpression)*)
    case OperApply(AbstractPredSym(name), args) =>
      if (args.isEmpty) Var(name) else Var(name)(args.map(displayExpression)*)
    case OperApply(op, args) => OperApply(op, args.map(displayExpression))
    case q: QuantifiedForm => q.copy(body = displayExpression(q.body))
    case other => other
  }

  object GiveFormula extends Subproblem("giveform",2,3) {
    override def applicable() = showModel
    override def answerHint = "forall x. ..., exists x. ..., and, or, not, ->, ="
    def question() =
      x"Give a closed, well-formed formula that uses all symbols of the signature."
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

  object GiveSignature extends Subproblem("givesig", 2, 3) {
    override def applicable() = !showModel
    override def answerHint = "Use any clear notation or write it in words"
    def question() = x"Give the smallest signature over which the formula is well formed."
    def solution() = {
      val symbols = sig.syms.map(sym => x"${describeSymbolKind(sym)} ${Var(sym.name)}")
      symbols match {
        case Nil => x"The empty signature."
        case only :: Nil => x"The signature with $only."
        case _ => x"The signature with ${SSnippet(symbols.init, ", ")} and ${symbols.last}."
      }
    }
    override def rubric = Some(AnswerRubric.of(
      AnswerClass(1, "Lists exactly the symbols in the model answer. Variables and built-in equality are excluded."),
      AnswerClass(1, "Gives the correct kind (function or predicate) and arity for every required symbol. A 0-ary function constant may also be called an individual constant.")
    ))
  }

  class ModelQuestion(id: String, expected: Boolean, exampleModel: Option[FOLFiniteModel],
                      showSyntax: Boolean)
      extends Subproblem(id, 2, 3) {
    override def multilineAnswer = true
    override def applicable() = !showModel && exampleModel.nonEmpty
    override def answerHint = """D = {0,1}
      |I(f)(x) = (x+1) mod 2
      |I(p) = {(0,0), (1,1)}
      |I(q)(x,y) = x < y""".stripMargin
    def question(): SText = {
      val truthValue = expected.toString
      val prompt = x"Give a finite model with a nonempty integer universe in which the above formula is $truthValue."
      if (showSyntax)
        prompt +
          x" Supported operations: +, -, *, mod (positive divisor), min, max; comparisons =, !=, <, <=, >, >=; true, false, not, and, or, ->." +
          x" Example notation (symbols and arities might not match the given formula): $exampleNotation"
      else prompt
    }
    private def exampleNotation: SText = new SText {
      private val code = answerHint.linesIterator.mkString("; ")
      def toHTML = s"<br><code>${Html.esc(code)}</code>"
      override def toString = s"\\newline\n\\verb|$code|"
    }
    def solution() = exampleModel.fold(x"No example model is available.")(describeModel)
    override def grader = Some(input => FOLModelInput.grade(input, sig, form, expected))
  }

  object GiveCountermodel extends ModelQuestion("givecountermod", expected = false,
    exampleModel = counterModel, showSyntax = true)
  object GiveModel extends ModelQuestion("givemod", expected = true,
    exampleModel = Some(mod), showSyntax = false)

  object InterpretTerm extends Subproblem("interpret",2,3) {
    override def applicable() = showModel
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

  class WitnessQuestion(formula: Expr) extends Subproblem("givewitness", 2, 3) {
    override def applicable() = showModel
    private val witnesses = FOL.satisfyingElements(mod, "x", formula)
    override def answerHint = "an integer from D"
    def question() = x"Give one element ${Var("x")} of ${Var("D")} for which ${displayExpression(formula)} is true in the given model."
    def solution() = x"For example, ${Equals(Var("x"), DInt(witnesses.head))}."
    override def checkSolution(input: String): CheckResult = input.toIntOption match {
      case None => MalformedInput("Enter a single integer.")
      case Some(value) if !mod.universe.contains(value) => Incorrect("That value is not in D.")
      case Some(value) if witnesses.contains(value) => Correct()
      case Some(_) => Incorrect("The formula is false for that value of x.")
    }
  }

  GroupConstraint(1, 1, GiveFormula)
  GroupConstraint(1, 1, GiveSignature)
  GroupConstraint(1, 1, GiveCountermodel)
  GroupConstraint(1, 1, GiveModel)
  GroupConstraint(1, 1, InterpretTerm)
  witnessFormula.foreach(formula => GroupConstraint(1, 1, new WitnessQuestion(formula)))
}
