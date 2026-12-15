package info.kwarc.probgen

/** Small finite FOL instances. Interpretations use arithmetic, while formulas
  * and terms use only the generated signature's abstract symbols.
  */
object FOLGenerator extends ProblemGenerator[FOLProblem] {
  def make(): FOLProblem = {
    val sig = generateSignature()
    val mod = generateModel(sig)

    FOL.wfs(sig)
    FOL.wfm(sig, mod)

    val form = generateFormula(sig, mod)
    // Keep the existing field name, but vary between an individual term and a
    // Boolean formula, so students must identify the result's type themselves.
    val term = generateInterpretationExpression(sig, mod)
    FOL.wff(sig, Nil, form)
    term match {
      case OperApply(AbstractFunSym(_), _) => FOL.wft(sig, Nil, term)
      case _ => FOL.wff(sig, Nil, term)
    }
    require(FOL.usedSymbols(form) == sig.names.toSet, "generated formula must use every signature symbol")
    require(FOL.interpret(mod, Context(), form).asBool, "generated model must satisfy the formula")

    FOLProblem(sig, mod, form, term)
  }

  private def generateSignature(): FOLSignature = {
    // Keep 3-4 symbols total, including at least one non-nullary function and
    // one predicate. Constants are optional and count as zero-arity functions.
    val total = Generator.chooseInt(3, 4)
    val constantCount = Generator.chooseInt(0, total - 2)
    val functionCount = Generator.chooseInt(1, total - constantCount - 1)
    val predicateCount = total - constantCount - functionCount
    def names(pool: List[String], count: Int) = {
      Generator.chooseSome(pool, count, count, allowRep = false).sorted
    }
    val constants = names(List("a", "b", "c"), constantCount).map(n => FOLSym(n, 0, predicate = false))
    val functions = names(List("f", "g", "h"), functionCount).map(n => FOLSym(n, Generator.chooseInt(1, 2), predicate = false))
    val predicates = names(List("p", "q", "r"), predicateCount).map(n => FOLSym(n, Generator.chooseInt(1, 2), predicate = true))
    FOLSignature(constants ++ functions ++ predicates)
  }

  private def generateModel(sig: FOLSignature): FOLFiniteModel = {
    val size = Generator.chooseInt(3, 5)
    val intps = sig.syms.map { sym =>
      val vars = List("x", "y").take(sym.arity)
      val args = vars.map(Var(_))
      val body: Expr = if (sym.arity == 0) DInt(Generator.chooseInt(0, size - 1))
      else if (!sym.predicate) {
        val sum = args.reduce[Expr]((left, right) => Plus(left, right))
        val shift = DInt(Generator.chooseInt(1, size - 1))
        val options: List[Expr] = List(
          Mod(Plus(sum, shift), DInt(size)),
          Mod(Minus(sum, shift), DInt(size)),
          Mod(Times(shift, sum), DInt(size))
        ) ++ (if (args.length == 2) List(Min(args*), Max(args*)) else Nil)
        Generator.choose(options)
      } else {
        val x = args.head
        val point = DInt(Generator.chooseInt(0, size - 1))
        val options: List[Expr] = if (args.length == 1) List(
          Equals(x, point),
          Less(x, DInt(Generator.chooseInt(1, size - 1))),
          Equals(Mod(x, DInt(2)), DInt(Generator.chooseInt(0, 1)))
        ) else {
          val y = args(1)
          List(Equals(x, y), NotEquals(x, y), Less(x, y),
            Equals(Mod(Plus(x, y), DInt(size)), point))
        }
        Generator.choose(options)
      }
      FOLSymIntp(sym.name, vars, body)
    }
    FOLFiniteModel(size, intps)
  }

  /** A term needs a constant or an in-scope variable as its leaf. */
  private def generateTerm(sig: FOLSignature, ctx: List[String], depth: Int,
                           forceFunction: Boolean = false): Expr = {
    val constants = sig.syms.filter(s => !s.predicate && s.arity == 0)
      .map(s => AbstractFunSym(s.name)())
    val leaves: List[Expr] = constants ++ ctx.map(Var(_))
    require(leaves.nonEmpty, "term generation needs a constant or an in-scope variable")
    if (depth == 0 || (!forceFunction && Generator.chooseBoolean(0.45))) Generator.choose(leaves)
    else {
      val sym = Generator.choose(sig.syms.filter(s => !s.predicate && s.arity > 0))
      AbstractFunSym(sym.name)(List.fill(sym.arity)(generateTerm(sig, ctx, depth - 1))*)
    }
  }

  private def generateAtom(sig: FOLSignature, ctx: List[String]): Expr = {
    def predicate(): Expr = {
      val sym = Generator.choose(sig.syms.filter(_.predicate))
      AbstractPredSym(sym.name)(List.fill(sym.arity)(generateTerm(sig, ctx, 1))*)
    }
    if (Generator.chooseBoolean(0.7)) predicate()
    else {
      val left = generateTerm(sig, ctx, 1)
      val right = generateTerm(sig, ctx, 1)
      // Avoid syntactically trivial equalities such as x = x.
      if (left == right) predicate() else Equals(left, right)
    }
  }

  private def generateBody(sig: FOLSignature, ctx: List[String], depth: Int): Expr = {
    if (depth == 0 || Generator.chooseBoolean(0.2)) generateAtom(sig, ctx)
    else Generator.chooseInt(0, 3) match {
      case 0 => negate(generateBody(sig, ctx, depth - 1))
      case connective =>
        val left = generateBody(sig, ctx, depth - 1)
        val right = generateBody(sig, ctx, depth - 1)
        connective match {
          case 1 => And(left, right)
          case 2 => Or(left, right)
          case _ => Implies(left, right)
        }
    }
  }

  private def negate(expr: Expr): Expr = expr match {
    case OperApply(Neg, Seq(body)) => body
    case _ => Neg(expr)
  }

  private def quantify(vars: List[String], body: Expr): Expr =
    vars.foldRight(body)((v, b) => QuantifiedForm(Generator.chooseBoolean(0.5), v, AbstractDomain, b))

  private def generateFormula(sig: FOLSignature, mod: FOLFiniteModel): Expr = {
    val vars = List("x", "y").take(Generator.chooseInt(1, 2))
    val required = sig.names.toSet
    val body = Iterator.fill(80)(generateBody(sig, vars, 2)).find { candidate =>
      FOL.usedSymbols(candidate) == required && vars.forall(candidate.fvs.contains)
    }.getOrElse {
      // A bounded fallback avoids an unending search when symbol coverage is
      // hard to achieve. Include each symbol and every quantified variable.
      val anchor: Expr = sig.syms.find(s => !s.predicate && s.arity == 0)
        .map(s => AbstractFunSym(s.name)())
        .getOrElse(generateTerm(sig, vars, 1, forceFunction = true))
      val atoms: List[Expr] = sig.syms.map { sym =>
        val args = List.tabulate(sym.arity)(i => Var(vars(i % vars.length)))
        if (sym.predicate) AbstractPredSym(sym.name)(args*)
        else Equals(AbstractFunSym(sym.name)(args*), Var(vars.head))
      } ++ vars.map(v => Equals(Var(v), anchor))
      atoms.reduce((left, right) => And(left, right))
    }
    val candidate = quantify(vars, body)
    // The model is our witness. If a candidate is false, its negation is true
    // in this model, preserving closure and signature-symbol coverage.
    if (FOL.interpret(mod, Context(), candidate).asBool) candidate else negate(candidate)
  }

  private def generateInterpretationExpression(sig: FOLSignature, mod: FOLFiniteModel): Expr = {
    val hasConstants = sig.syms.exists(s => !s.predicate && s.arity == 0)
    if (hasConstants && Generator.chooseBoolean(0.5))
      generateGroundInterpretationTerm(sig)
    else {
      // Without constants, individual terms necessarily contain variables, so
      // bind them before asking students for an interpretation without an assignment.
      val expected = Generator.chooseBoolean(0.5)
      if (!hasConstants || Generator.chooseBoolean(0.25))
        generateQuantifiedInterpretation(sig, mod, expected)
      else {
        val candidate = generateBody(sig, Nil, 1)
        // Balance true and false answers instead of inheriting a bias from the model.
        if (FOL.interpret(mod, Context(), candidate).asBool == expected) candidate else negate(candidate)
      }
    }
  }

  private def generateGroundInterpretationTerm(sig: FOLSignature): Expr = {
    val constants = sig.syms.filter(s => !s.predicate && s.arity == 0)
    val functions = sig.syms.filter(s => !s.predicate && s.arity > 0)
    def constant(): Expr = AbstractFunSym(Generator.choose(constants).name)()

    // Depth alone allowed generation to stop at f(c). Build a chain explicitly
    // so every integer interpretation question requires 2-3 function applications.
    (0 until Generator.chooseInt(2, 3)).foldLeft(constant()) { (nested, _) =>
      val sym = Generator.choose(functions)
      val args = List.fill(sym.arity)(constant())
        .updated(Generator.chooseInt(0, sym.arity - 1), nested)
      AbstractFunSym(sym.name)(args*)
    }
  }

  private def generateQuantifiedInterpretation(sig: FOLSignature, mod: FOLFiniteModel,
                                               expected: Boolean): Expr = {
    val x = Var("x")
    val predicate = Generator.choose(sig.syms.filter(_.predicate))
    val function = Generator.choose(sig.syms.filter(s => !s.predicate && s.arity > 0))
    val args = List.fill[Expr](predicate.arity)(x)
    val appliedFunction = AbstractFunSym(function.name)(List.fill(function.arity)(x)*)
    val nestedArgs = args.updated(Generator.chooseInt(0, predicate.arity - 1), appliedFunction)

    // At most three symbol/operator occurrences, excluding variables:
    // Q x. p(x), not Q x. p(x), or Q x. p(g(x)). Binary symbols work too.
    val candidates = List(true, false).flatMap { universal =>
      val plain = QuantifiedForm(universal, "x", AbstractDomain, AbstractPredSym(predicate.name)(args*))
      val nested = QuantifiedForm(universal, "x", AbstractDomain, AbstractPredSym(predicate.name)(nestedArgs*))
      List(plain, Neg(plain), nested)
    }
    // The plain/negated pair guarantees a candidate of either truth value.
    // Filter before choosing, rather than adding a fourth operator afterwards.
    Generator.choose(candidates.filter(c => FOL.interpret(mod, Context(), c).asBool == expected))
  }
}
