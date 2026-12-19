package info.kwarc.probgen

import SText.*

/**
  * Variant A (showModel = true) gives the signature and model.
  * A1: write a closed formula that uses every signature symbol.
  * A1*: also require the formula to be true in the given model.
  * A2: evaluate an expression in the given model.
  * A3: give one element of D satisfying the formula, or "-" if none exists.
  * A3*: give all satisfying elements, or "-" if none exist.
  *
  * Variant B (showModel = false) gives one or two closed formulas.
  * B1: give the smallest shared signature and use the self-grading rubric.
  * B2: give a finite model that makes the formula false.
  * B3: give a finite model that makes the formula true.
  * B2*: give one model making A true and B false. This replaces B2 and B3.
  *
  * Preconditions: wfs(sig), wfm(sig,mod), wff(sig,Nil,form).
  * If present, the interpretation expression must be a closed term or formula,
  * and the second formula must be closed and well formed over sig.
  */
case class FOLProblem(sig: FOLSignature, mod: FOLFiniteModel, form: Expr,
                      showModel: Boolean = true,
                      term: Option[Expr] = None,
                      counterModel: Option[FOLFiniteModel] = None,
                      witnessFormula: Option[Expr] = None,
                      requireTrueFormula: Boolean = false,
                      askForAllWitnesses: Boolean = false,
                      secondFormula: Option[Expr] = None) extends Problem[FOLProblem] {
  def intro(): SText = if (showModel) {
    SSnippet(List(
      x"Consider the following ${Words.folSignature} of ${Words.firstOrderLogicWithEquality}:",
      SItemize(sig.syms.map(sym => x"${Var(sym.name)}: ${describeSymbolKind(sym)}.")*),
      describeModel(mod)
    ))
  } else secondFormula match {
    case Some(other) => SSnippet(List(
      x"Consider the following formulas of ${Words.firstOrderLogicWithEquality}.",
      SItemize(x"${Var("A")} = ${displayExpression(form)}", x"${Var("B")} = ${displayExpression(other)}")
    ))
    case None => x"Consider the following formula of ${Words.firstOrderLogicWithEquality}: ${displayExpression(form)}."
  }

  private def describeSymbolKind(sym: FOLSym): SText = {
    val kind = if (sym.predicate) Words.predicateConstant else Words.functionConstant
    val arity = Words.arity.copy(text = s"${sym.arity}-ary")
    x"a $arity $kind"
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
      x"The following finite ${Words.folModel} has ${Words.universe} ${Equals(Var("D"), universe)} and ${Words.interpretation} ${Var("I")}:",
      SItemize(interpretations*),
      x"The ${Words.interpretation} arguments range over ${Var("D")}."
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

  object GiveFormula extends Subproblem("giveform", 3, 3) {
    override def applicable() = showModel
    override def answerHint = "forall x. ..., exists x. ..., and, or, not, ->, ="
    def question() = {
      val prompt = x"Give a ${Words.closed}, ${Words.wellFormed} formula that uses all symbols of the ${Words.folSignature}"
      if (requireTrueFormula) prompt + x" and is true in the given ${Words.folModel}."
      else prompt + x"."
    }
    def solution() = x"One possible formula is ${displayExpression(form)}."
    override def grader = Some(input => Grader.onParsed(FOLParser.parseFormula(input, sig)) { formula =>
      try {
        FOL.wff(sig, Nil, formula)
        val missing = sig.names.filterNot(FOL.usedSymbols(formula).contains)
        if (missing.nonEmpty)
          PartiallyCorrect(0.5, s"The formula is well formed, but it does not use: ${Html.codeList(missing)}.")
        else if (requireTrueFormula && !FOL.interpret(mod, Context(), formula).asBool)
          PartiallyCorrect(0.5, "The formula uses every symbol of the signature, but it is false in the given model.")
        else Correct()
      } catch { case FOL.Illformed(msg) => Incorrect(Html.esc(msg)) }
    })
  }

  object GiveSignature extends Subproblem("givesig", 2, 3) {
    override def applicable() = !showModel
    override def answerHint = "Use any clear notation or write it in words"
    def question() = {
      val formulas = if (secondFormula.nonEmpty) "both formulas are" else "the formula is"
      x"Give the smallest ${Words.folSignature} over which $formulas ${Words.wellFormed.copy(text = "well formed")}."
    }
    def solution() = {
      val symbols = sig.syms.map(sym => x"${describeSymbolKind(sym)} ${Var(sym.name)}")
      symbols match {
        case Nil => x"The empty ${Words.folSignature}."
        case only :: Nil => x"The ${Words.folSignature} with $only."
        case _ => x"The ${Words.folSignature} with ${SSnippet(symbols.init, ", ")} and ${symbols.last}."
      }
    }
    override def rubric = Some(AnswerRubric.of(
      AnswerClass(1, "Lists exactly the symbols in the model answer. Variables and built-in equality are excluded."),
      AnswerClass(1, "Gives the correct kind (function or predicate) and arity for every required symbol. A 0-ary function constant may also be called an individual constant.")
    ))
  }

  class ModelQuestion(id: String, points: Int, goal: SText, exampleModel: Option[FOLFiniteModel],
                      showSyntax: Boolean, gradeAnswer: Grader)
      extends Subproblem(id, points, 3) {
    override def multilineAnswer = true
    override def applicable() = !showModel && exampleModel.nonEmpty
    override def answerHint = """D = {0,1}
      |I(f)(x) = (x+1) mod 2
      |I(p) = {(0,0), (1,1)}
      |I(q)(x,y) = x < y""".stripMargin
    def question(): SText = {
      val prompt = x"Give a finite ${Words.folModel} with a nonempty integer ${Words.universe} in which $goal."
      if (showSyntax)
        prompt +
          x" Supported operations: +, -, *, mod (positive divisor), min, max; comparisons =, !=, <, <=, >, >=; true, false, not, and, or, ->." +
          x" Example notation (symbols and ${Words.arity.s} might not match the given formula): $exampleNotation"
      else prompt
    }
    private def exampleNotation: SText = new SText {
      private val code = answerHint.linesIterator.mkString("; ")
      def toHTML = s"<br><code>${Html.esc(code)}</code>"
      override def toString = s"\\newline\n\\verb|$code|"
    }
    def solution() = exampleModel.fold(x"No example model is available.")(describeModel)
    override def grader = Some(gradeAnswer)
  }

  object GiveCountermodel extends ModelQuestion("givecountermod", 3, x"the above formula is false",
    counterModel, showSyntax = true, gradeAnswer = input => FOLModelInput.grade(input, sig, form, expected = false))
  object GiveModel extends ModelQuestion("givemod", 4, x"the above formula is true",
    Option.when(secondFormula.isEmpty)(mod), showSyntax = false,
    gradeAnswer = input => FOLModelInput.grade(input, sig, form, expected = true))

  class InterpretTerm(term: Expr) extends Subproblem("interpret", 3, 3) {
    override def applicable() = showModel
    val termI = {
      term match {
        case Var(_) | OperApply(AbstractFunSym(_), _) => FOL.wft(sig, Nil, term)
        case _ => FOL.wff(sig, Nil, term)
      }
      FOL.interpret(mod, Context(), term)
    }

    override def answerHint = "an integer, true, or false"
    def question() = x"Using the ${Words.folModel} above, give the ${Words.interpretation} of ${displayExpression(term)}."
    def solution() = x"The ${Words.interpretation} of ${displayExpression(term)} is $termI."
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

  class WitnessQuestion(formula: Expr) extends Subproblem("givewitness", 3, 3) {
    override def applicable() = showModel
    private val witnesses = FOL.satisfyingElements(mod, "x", formula)
    private val setGrader = ExprSetGrader(witnesses.map(DInt(_)), "element")
    override def answerHint = if (askForAllWitnesses) "integers separated by commas, or -" else "an integer from D or -"
    def question() = {
      val prompt = if (askForAllWitnesses)
        x"Give all elements ${Var("x")} of ${Var("D")} for which ${displayExpression(formula)} is true in the given ${Words.folModel}."
      else x"Give one element ${Var("x")} of ${Var("D")} for which ${displayExpression(formula)} is true in the given ${Words.folModel}."
      prompt + x" Enter '-' if no such element exists."
    }
    def solution() = witnesses.headOption match {
      case Some(_) if askForAllWitnesses => x"The set of solutions is ${FinSet(witnesses.map(DInt(_))*)}."
      case Some(value) => x"For example, ${Equals(Var("x"), DInt(value))}."
      case None => x"No element of ${Var("D")} makes the formula true. The answer is '-'."
    }
    override def checkSolution(input: String): CheckResult = if (input == "-") {
      if (witnesses.isEmpty) Correct() else Incorrect("There is an element of D that makes the formula true.")
    } else if (askForAllWitnesses) setGrader.grade(input)
    else input.toIntOption match {
      case None => MalformedInput("Enter a single integer or '-'.")
      case Some(value) if !mod.universe.contains(value) => Incorrect("That value is not in D.")
      case Some(value) if witnesses.contains(value) => Correct()
      case Some(_) => Incorrect("The formula is false for that value of x.")
    }
  }

  GroupConstraint(1, 1, GiveFormula)       // A1 or A1*
  GroupConstraint(1, 1, GiveSignature)     // B1
  secondFormula match {
    case Some(other) =>
      GroupConstraint(1, 1, new ModelQuestion("givepairedmodel", 7,
        x"${Var("A")} is true and ${Var("B")} is false", Some(mod), showSyntax = true,
        gradeAnswer = input => FOLModelInput.gradePair(input, sig, form, other))) // B2*
    case None => GroupConstraint(1, 1, GiveCountermodel) // B2 with one formula
  }
  GroupConstraint(1, 1, GiveModel)         // B3
  term.foreach(expr => GroupConstraint(1, 1, new InterpretTerm(expr)))           // A2
  witnessFormula.foreach(formula => GroupConstraint(1, 1, new WitnessQuestion(formula))) // A3 or A3*
}
