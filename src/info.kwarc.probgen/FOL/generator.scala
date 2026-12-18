package info.kwarc.probgen

/** Small finite FOL instances. Interpretations use arithmetic, while formulas
  * and terms use only the generated signature's abstract symbols.
  */
object FOLGenerator extends ProblemGenerator[FOLProblem] {
  def make(): FOLProblem = {
    val showModel = Generator.chooseBoolean(0.5)
    val availableSymbols = generateSignature()
    val (sig, mod, form, witnessFormula) = generateConstructionInstance(availableSymbols, showModel)
    val counterModel = singletonModels(sig).find(m => !FOL.interpret(m, Context(), form).asBool)
      .getOrElse(throw new IllegalStateException("generated formula must have a singleton countermodel"))

    FOL.wfs(sig)
    FOL.wfm(sig, mod)

    // Keep the existing field name, but vary between an individual term and a
    // Boolean formula, so students must identify the result's type themselves.
    val term = if (showModel) generateInterpretationExpression(sig, mod) else form
    FOL.wff(sig, Nil, form)
    term match {
      case OperApply(AbstractFunSym(_), _) => FOL.wft(sig, Nil, term)
      case _ => FOL.wff(sig, Nil, term)
    }
    require(FOL.usedSymbols(form) == sig.names.toSet, "generated formula must use every signature symbol")
    require(FOL.interpret(mod, Context(), form).asBool, "generated model must satisfy the formula")
    FOL.wfm(sig, counterModel)
    require(!FOL.interpret(counterModel, Context(), form).asBool, "generated countermodel must falsify the formula")

    FOLProblem(sig, mod, form, term, showModel = showModel, counterModel = Some(counterModel),
      witnessFormula = witnessFormula)
  }

  private def generateSignature(): FOLSignature = {
    // Keep 3-4 symbols total, including at least one non-nullary function and
    // one predicate. Constants are optional and count as zero-arity functions.
    val total = Generator.chooseInt(3, 4)
    val constantCount = Generator.chooseInt(0, total - 2)
    // At most two predicates leaves room to repeat one in a short formula.
    val functionCount = Generator.chooseInt(math.max(1, total - constantCount - 2), total - constantCount - 1)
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

  private def generateFormulaCandidate(sig: FOLSignature): Expr = {
    val x = Var("x")
    var constants: List[Expr] = sig.syms.filter(s => !s.predicate && s.arity == 0)
      .map(s => AbstractFunSym(s.name)())
    def constantOrVariable(): Expr = constants match {
      case head :: tail => constants = tail; head
      case Nil => x
    }
    // Cover function symbols in one term, retaining x as a genuine free variable.
    // Use constants in spare argument positions before adding extra equalities.
    val functions = sig.syms.filter(s => !s.predicate && s.arity > 0)
    val term = functions.foldLeft[Expr](x) { (nested, sym) =>
      AbstractFunSym(sym.name)((nested :: List.fill(sym.arity - 1)(constantOrVariable()))*)
    }
    val predicates = sig.syms.filter(_.predicate)
    val firstNegated = Generator.chooseBoolean(0.5)
    val predicateAtoms: List[Expr] = predicates.zipWithIndex.map { (sym, index) =>
      val first = if (index == 0) term else constantOrVariable()
      val atom = AbstractPredSym(sym.name)((first :: List.fill(sym.arity - 1)(constantOrVariable()))*)
      val isNegated = if (index == 0) firstNegated else Generator.chooseBoolean(0.5)
      if (isNegated) Neg(atom) else atom
    }
    // Reuse a predicate with opposite polarity and different arguments. In a
    // singleton all arguments collapse, exposing conflicting requirements.
    val repeated = AbstractPredSym(predicates.head.name)(List.fill(predicates.head.arity)(constantOrVariable())*)
    val opposite = if (firstNegated) repeated else Neg(repeated)
    val atoms = predicateAtoms ++ List(opposite) ++ constants.map { c =>
      val atom = Equals(x, c)
      if (Generator.chooseBoolean(0.5)) Neg(atom) else atom
    }
    // With 3-4 signature symbols this produces at most three atoms. Longer
    // chains use just one connective kind, avoiding nested implications.
    val connective = Generator.chooseInt(0, if (atoms.size == 2) 2 else 1)
    val body = atoms.reduce { (left, right) => connective match {
      case 0 => And(left, right)
      case 1 => Or(left, right)
      case _ => Implies(left, right)
    }}
    quantify(List("x"), body)
  }

  private enum FormulaFamily {
    case UnequalTerms, OppositePredicateValues, ReachTarget, QuantifiedPredicate
  }

  private def generateFamilyCandidate(available: FOLSignature, family: FormulaFamily): Expr = {
    import FormulaFamily.*
    val x = Var("x")
    val hasConstants = available.syms.exists(s => !s.predicate && s.arity == 0)
    val ground = hasConstants && Generator.chooseBoolean(0.25)
    val ctx = if (ground) Nil else List("x")
    val functions = available.syms.filter(s => !s.predicate && s.arity > 0)
    val predicates = available.syms.filter(_.predicate)
    def term(): Expr = generateTerm(available, ctx, 1)
    def close(body: Expr, universal: Boolean): Expr =
      if (body.fvs.contains("x")) QuantifiedForm(universal, "x", AbstractDomain, body) else body

    family match {
      case UnequalTerms =>
        val universal = !ground && Generator.chooseBoolean(0.65)
        if (!ground && Generator.chooseBoolean(0.35)) {
          // A universal version forces the function to have no fixed points.
          val f = Generator.choose(functions)
          val applied = AbstractFunSym(f.name)(List.fill(f.arity)(x)*)
          close(Neg(Equals(applied, x)), universal)
        } else close(Neg(Equals(term(), term())), universal)

      case OppositePredicateValues =>
        val binaryPredicates = predicates.filter(_.arity == 2)
        if (!ground && binaryPredicates.nonEmpty && Generator.chooseBoolean(0.45)) {
          val p = AbstractPredSym(Generator.choose(binaryPredicates).name)
          val f = Generator.choose(functions)
          val other = AbstractFunSym(f.name)((x :: List.fill(f.arity - 1)(term()))*)
          val pair = List(x, x).updated(Generator.chooseInt(0, 1), other)
          close(And(p(pair*), Neg(p(x, x))), universal = true)
        } else {
          val sym = Generator.choose(predicates)
          val p = AbstractPredSym(sym.name)
          val positive = p(List.fill(sym.arity)(term())*)
          val negative = p(List.fill(sym.arity)(term())*)
          close(And(positive, Neg(negative)), universal = false)
        }

      case ReachTarget =>
        val f = Generator.choose(functions)
        val args = List.fill(f.arity)(term())
        val target = term()
        val distinctInput = Generator.choose(args)
        val reaches = Equals(AbstractFunSym(f.name)(args*), target)
        close(And(reaches, Neg(Equals(distinctInput, target))), universal = false)

      case QuantifiedPredicate =>
        val predicate = Generator.choose(predicates)
        val args = List.fill[Expr](predicate.arity)(x)
        val constants = available.syms.filter(s => !s.predicate && s.arity == 0)
        val argument = if (predicate.arity > 1 && hasConstants && Generator.chooseBoolean(0.5)) {
          AbstractFunSym(Generator.choose(constants).name)()
        } else {
          val f = Generator.choose(functions)
          val otherArgs = List.fill(f.arity - 1)(generateTerm(available, List("x"), 0))
          AbstractFunSym(f.name)((x :: otherArgs)*)
        }
        val atom = AbstractPredSym(predicate.name)(args.updated(Generator.chooseInt(0, predicate.arity - 1), argument)*)
        val body = if (Generator.chooseBoolean(0.5)) atom else Neg(atom)
        close(body, universal = Generator.chooseBoolean(0.5))
    }
  }

  /** Exhaustive, not sampled: every singleton function is forced to return the
    * sole element, and each predicate has exactly one Boolean table entry.
    * The element's integer label is irrelevant to these abstract formulas.
    */
  private def singletonModels(sig: FOLSignature): List[FOLFiniteModel] = {
    val predicates = sig.syms.filter(_.predicate)
    (0 until (1 << predicates.size)).toList.map { mask =>
      val intps = sig.syms.map { sym =>
        val body = if (sym.predicate) DBool((mask & (1 << predicates.indexOf(sym))) != 0) else DInt(0)
        FOLSymIntp(sym.name, List("x", "y").take(sym.arity), body)
      }
      FOLFiniteModel(1, intps)
    }
  }

  private def generateConstructionInstance(available: FOLSignature, showModel: Boolean):
      (FOLSignature, FOLFiniteModel, Expr, Option[Expr]) = {
    val family = Generator.choose(FormulaFamily.values.toList)
    val useSingleton = !showModel && family == FormulaFamily.QuantifiedPredicate
    Iterator.continually {
      // The full-signature exercise takes about five candidates on average.
      val formula = if (showModel) generateFormulaCandidate(available) else generateFamilyCandidate(available, family)
      val used = FOL.usedSymbols(formula)
      val signature = FOLSignature(available.syms.filter(s => used.contains(s.name)))
      (signature, formula)
    }
      .flatMap { (signature, formula) =>
        def satisfies(model: FOLFiniteModel): Boolean = FOL.interpret(model, Context(), formula).asBool
        val singleton = singletonModels(signature).find(satisfies)
        val models = if (useSingleton) singleton.iterator
          else if (singleton.isEmpty) Iterator.fill(12)(generateModel(signature)).filter(satisfies)
          else Iterator.empty
        models.flatMap { model =>
          if (showModel)
            generateWitnessFormula(signature, model).map(witness => (signature, model, formula, Some(witness)))
          else Some((signature, model, formula, None))
        }
      }.next()
  }

  // A2 in 30,000 variant A problems: 35.4% true, 35.6% false, 29.0% integer.
  // Among Boolean answers, 49.9% were true.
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

  // A3 in the same sample: 2.03 witnesses on average, with 1 to 4 observed.
  // The shares for 1, 2, 3, and 4 witnesses were 37.6%, 33.8%, 16.4%, and 12.1%.
  private def generateWitnessFormula(sig: FOLSignature, mod: FOLFiniteModel): Option[Expr] = {
    val x = Var("x")
    val predicates = sig.syms.filter(_.predicate)
    val functions = sig.syms.filter(s => !s.predicate && s.arity > 0)
    def candidate(): Expr = {
      val predicate = Generator.choose(predicates)
      val function = Generator.choose(functions)
      // Keep at least one x in the function application.
      val inputs = x :: List.fill(function.arity - 1)(generateTerm(sig, List("x"), 0))
      val applied = AbstractFunSym(function.name)(inputs*)
      val args = List.fill(predicate.arity)(generateTerm(sig, List("x"), 0))
        .updated(Generator.chooseInt(0, predicate.arity - 1), applied)
      val atom = AbstractPredSym(predicate.name)(args*)
      if (Generator.chooseBoolean(0.5)) Neg(atom) else atom
    }

    // A3 requires both a valid witness and an element that makes the formula false.
    val formula = Iterator.fill(24)(candidate()).find { expr =>
      val witnesses = FOL.satisfyingElements(mod, "x", expr)
      witnesses.nonEmpty && witnesses.size < mod.size
    }
    formula.foreach(FOL.wff(sig, List("x"), _))
    formula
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
    // Q x. p(x), Q x. not p(x), or Q x. p(g(x)). Binary symbols work too.
    val candidates = List(true, false).flatMap { universal =>
      val atom = AbstractPredSym(predicate.name)(args*)
      val plain = QuantifiedForm(universal, "x", AbstractDomain, atom)
      val negative = QuantifiedForm(universal, "x", AbstractDomain, Neg(atom))
      val nested = QuantifiedForm(universal, "x", AbstractDomain, AbstractPredSym(predicate.name)(nestedArgs*))
      List(plain, negative, nested)
    }
    // Both quantifier kinds paired with positive and negative bodies give
    // candidates of either truth value.
    // Filter before choosing, rather than adding a fourth operator afterwards.
    Generator.choose(candidates.filter(c => FOL.interpret(mod, Context(), c).asBool == expected))
  }
}
