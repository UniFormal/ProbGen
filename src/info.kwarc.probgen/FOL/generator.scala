package info.kwarc.probgen

import scala.util.Random

/** Small finite FOL instances. Interpretations use arithmetic, while formulas
  * and terms use only the generated signature's abstract symbols.
  *
  * See problem.scala for the questions in variants A and B.
  */
object FOLGenerator extends ProblemGenerator[FOLProblem] {
  private val functionNames = List("f", "g", "h")
  private val predicateNames = List("p", "q", "r")

  def make(): FOLProblem = {
    if (Generator.chooseBoolean(0.5)) generateInterpretationProblem(generateSignature())
    else if (Generator.chooseInt(1, 3) == 1) generatePairedConstructionProblem() // B2*
    else generateConstructionProblem(generateSignature())
  }

  // Variant A: generate the displayed model and the expressions for A1–A3.
  private def generateInterpretationProblem(sig: FOLSignature): FOLProblem = {
    val model = generateModel(sig)
    val requireTrueFormula = Generator.chooseInt(1, 3) == 1 // A1*: also true in the given model
    val askForAllWitnesses = Generator.chooseInt(1, 3) == 1 // A3*: give all witnesses
    val example = generateSignatureExample(sig, model, requireTrueFormula)
    val term = generateInterpretationExpression(sig, model)
    FOL.wfm(sig, model)
    FOL.wff(sig, Nil, example)
    require(FOL.usedSymbols(example) == sig.names.toSet, "A1 example must use the whole signature")
    FOLProblem(sig, model, example, showModel = true, term = Some(term),
      witnessFormula = Some(generateWitnessFormula(sig, model)),
      requireTrueFormula = requireTrueFormula, askForAllWitnesses = askForAllWitnesses)
  }

  // For A1*, choose each atom's polarity at one witness and bind x existentially.
  private def generateSignatureExample(sig: FOLSignature, model: FOLFiniteModel,
                                       requireTrueFormula: Boolean): Expr = {
    val witness = Option.when(requireTrueFormula)(Context("x" -> Generator.choose(model.universe)))
    val nested = functions(sig).foldLeft[Expr](x) { (term, f) =>
      AbstractFunSym(f.name)((term :: List.fill(f.arity - 1)(x))*)
    }
    val atoms = predicates(sig).zipWithIndex.map { (p, i) =>
      val first = if (i == 0) nested else x
      AbstractPredSym(p.name)((first :: List.fill(p.arity - 1)(x))*)
    } ++ constants(sig).map(c => Equals(x, c))
    val conjuncts = atoms.map { atom =>
      if (witness.exists(ctx => !FOL.interpret(model, ctx, atom).asBool)) Neg(atom) else atom
    }
    QuantifiedForm(witness.isEmpty, "x", AbstractDomain, conjuncts.reduce((left, right) => And(left, right)))
  }

  // A2 in 30,000 variant A problems: 35.2% true, 35.6% false, 29.2% integer.
  // Among Boolean answers, 49.7% were true.
  private def generateInterpretationExpression(sig: FOLSignature, mod: FOLFiniteModel): Expr = {
    val hasConstants = constants(sig).nonEmpty
    if (hasConstants && Generator.chooseBoolean(0.5))
      generateGroundInterpretationTerm(sig)
    else {
      // Without constants, individual terms necessarily contain variables, so
      // bind them before asking students for an interpretation without an assignment.
      val expected = Generator.chooseBoolean(0.5)
      if (!hasConstants || Generator.chooseBoolean(0.25))
        generateQuantifiedInterpretation(sig, mod, expected)
      else {
        val candidate = generateGroundFormula(sig)
        // Balance true and false answers instead of inheriting a bias from the model.
        if (FOL.interpret(mod, Context(), candidate).asBool == expected) candidate else negate(candidate)
      }
    }
  }

  private def generateGroundInterpretationTerm(sig: FOLSignature): Expr = {
    val leaves = constants(sig)
    val functionSymbols = functions(sig)
    def constant(): Expr = Generator.choose(leaves)

    // Depth alone allowed generation to stop at f(c). Build a chain explicitly
    // so every integer interpretation question requires 2-3 function applications.
    (0 until Generator.chooseInt(2, 3)).foldLeft(constant()) { (nested, _) =>
      val sym = Generator.choose(functionSymbols)
      val args = List.fill(sym.arity)(constant())
        .updated(Generator.chooseInt(0, sym.arity - 1), nested)
      AbstractFunSym(sym.name)(args*)
    }
  }

  private def generateGroundFormula(sig: FOLSignature): Expr = {
    val leaves = constants(sig)
    def atom(): Expr = {
      val left = shallowTerm(sig, leaves)
      val right = shallowTerm(sig, leaves)
      if (left != right && Generator.chooseBoolean(0.3)) Equals(left, right)
      else {
        val p = Generator.choose(predicates(sig))
        AbstractPredSym(p.name)(List.fill(p.arity)(shallowTerm(sig, leaves))*)
      }
    }
    if (Generator.chooseBoolean(0.2)) atom()
    else Generator.chooseInt(0, 3) match {
      case 0 => Neg(atom())
      case 1 => And(atom(), atom())
      case 2 => Or(atom(), atom())
      case _ => Implies(atom(), atom())
    }
  }

  private def negate(expr: Expr): Expr = expr match {
    case OperApply(Neg, Seq(body)) => body
    case _ => Neg(expr)
  }

  private def generateQuantifiedInterpretation(sig: FOLSignature, mod: FOLFiniteModel,
                                               expected: Boolean): Expr = {
    val p = Generator.choose(predicates(sig))
    val atom = AbstractPredSym(p.name)(List.fill(p.arity)(x)*)
    val nested = predicateWithFunction(sig, p, () => x)
    // Keep at most three operators or symbols, excluding variables.
    val candidates = for {
      universal <- List(true, false)
      body <- List(atom, Neg(atom), nested)
    } yield QuantifiedForm(universal, "x", AbstractDomain, body)
    Generator.choose(candidates.filter(c => FOL.interpret(mod, Context(), c).asBool == expected))
  }

  // A3 in the same sample: 1.58 witnesses on average, with 0 to 4 observed.
  // For 0 (answer "-"), 1, 2, 3, and 4 witnesses, the shares were 21.5%, 29.2%, 28.2%, 12.4%, and 8.7%.
  private def generateWitnessFormula(sig: FOLSignature, mod: FOLFiniteModel): Expr = {
    val leaves = x :: constants(sig)
    val atom = predicateWithFunction(sig, Generator.choose(predicates(sig)), () => Generator.choose(leaves))
    val count = FOL.satisfyingElements(mod, "x", atom).size
    // Keep an empty witness set when the atom is constant on D.
    val formula = if (count == mod.size || (count > 0 && Generator.chooseBoolean(0.5))) Neg(atom) else atom
    FOL.wff(sig, List("x"), formula)
    formula
  }

  private def predicateWithFunction(sig: FOLSignature, p: FOLSym, sampleLeaf: () => Expr): Expr = {
    val f = Generator.choose(functions(sig))
    val applied = AbstractFunSym(f.name)((x :: List.fill(f.arity - 1)(sampleLeaf()))*)
    val args = List.fill(p.arity)(sampleLeaf()).updated(Generator.chooseInt(0, p.arity - 1), applied)
    AbstractPredSym(p.name)(args*)
  }

  private enum FormulaFamily {
    case UnequalTerms, OppositePredicateValues, ReachTarget
  }

  private def generateFamilyCandidate(available: FOLSignature, family: FormulaFamily): Expr = {
    import FormulaFamily.*
    val constantTerms = constants(available)
    val ground = constantTerms.nonEmpty && Generator.chooseBoolean(0.25)
    val leaves = if (ground) constantTerms else x :: constantTerms
    val functionSymbols = functions(available)
    val predicateSymbols = predicates(available)
    def term(): Expr = shallowTerm(available, leaves)
    def close(body: Expr, universal: Boolean): Expr =
      if (body.fvs.contains("x")) QuantifiedForm(universal, "x", AbstractDomain, body) else body

    family match {
      case UnequalTerms =>
        val universal = !ground && Generator.chooseBoolean(0.65)
        if (!ground && Generator.chooseBoolean(0.35)) {
          // A universal version forces the function to have no fixed points.
          val f = Generator.choose(functionSymbols)
          val applied = AbstractFunSym(f.name)(List.fill(f.arity)(x)*)
          close(Neg(Equals(applied, x)), universal)
        } else close(Neg(Equals(term(), term())), universal)

      case OppositePredicateValues =>
        val binaryPredicates = predicateSymbols.filter(_.arity == 2)
        if (!ground && binaryPredicates.nonEmpty && Generator.chooseBoolean(0.45)) {
          val p = AbstractPredSym(Generator.choose(binaryPredicates).name)
          val f = Generator.choose(functionSymbols)
          val other = AbstractFunSym(f.name)((x :: List.fill(f.arity - 1)(term()))*)
          val pair = List(x, x).updated(Generator.chooseInt(0, 1), other)
          close(And(p(pair*), Neg(p(x, x))), universal = true)
        } else {
          val sym = Generator.choose(predicateSymbols)
          val p = AbstractPredSym(sym.name)
          val positive = p(List.fill(sym.arity)(term())*)
          val negative = p(List.fill(sym.arity)(term())*)
          close(And(positive, Neg(negative)), universal = false)
        }

      case ReachTarget =>
        val f = Generator.choose(functionSymbols)
        val target = AbstractFunSym(f.name)(List.fill(f.arity)(x)*)
        val predicate = Generator.choose(predicateSymbols)
        val p = AbstractPredSym(predicate.name)
        val onInput = p(x)
        val coverage = close(Or(onInput, p(target)), universal = true)
        val needsTarget = close(Neg(onInput), universal = false)
        if (Generator.chooseBoolean(0.5)) And(coverage, needsTarget)
        else And(needsTarget, coverage)
    }
  }

  private def interpretation(sym: FOLSym, body: Expr): FOLSymIntp =
    FOLSymIntp(sym.name, List("x", "y").take(sym.arity), body)

  // Variant B: derive the signature for B1 and find example models for B2 and B3.
  private def generateConstructionProblem(available: FOLSignature): FOLProblem = {
    val family = Generator.choose(FormulaFamily.values.toList)
    val candidateSignature = if (family == FormulaFamily.ReachTarget)
      FOLSignature(available.syms.map(s => if (s.predicate) s.copy(arity = 1) else s))
    else available
    val (sig, model, formula) = Iterator.continually(generateFamilyCandidate(candidateSignature, family)).flatMap { formula =>
      val used = FOL.usedSymbols(formula)
      val signature = FOLSignature(candidateSignature.syms.filter(s => used.contains(s.name)))
      def satisfies(model: FOLFiniteModel): Boolean = FOL.interpret(model, Context(), formula).asBool
      Iterator.fill(12)(generateModel(signature)).find(satisfies)
        .map(witness => (signature, witness, formula))
    }.next()

    // On a singleton all terms agree and each predicate application has the same value.
    val countermodel = FOLFiniteModel(1, sig.syms.map { sym =>
      interpretation(sym, if (sym.predicate) DBool(false) else DInt(0))
    })
    FOL.wff(sig, Nil, formula)
    FOL.wfm(sig, model)
    FOL.wfm(sig, countermodel)
    require(!FOL.interpret(countermodel, Context(), formula).asBool, "B2 example must falsify the formula")
    FOLProblem(sig, model, formula, showModel = false, counterModel = Some(countermodel))
  }

  private enum PairedFormulaFamily {
    case LocalWitnesses, TwoPredicateWitnesses, UndoMove
  }

  // B2*: vary the symbol names in one of three fixed formula pairs.
  private def generatePairedConstructionProblem(): FOLProblem = {
    import PairedFormulaFamily.*
    val family = Generator.choose(PairedFormulaFamily.values.toList)
    val y = Var("y")
    val function = FOLSym(Generator.choose(functionNames), 1, predicate = false)
    val predicateArity = if (family == TwoPredicateWitnesses) 1 else 2
    val predicate = FOLSym(Generator.choose(predicateNames), predicateArity, predicate = true)
    val f = AbstractFunSym(function.name)
    val p = AbstractPredSym(predicate.name)
    def forall(variable: Var, body: Expr): Expr = QuantifiedForm(true, variable.name, AbstractDomain, body)
    def exists(variable: Var, body: Expr): Expr = QuantifiedForm(false, variable.name, AbstractDomain, body)

    val (definitions, a, b) = family match {
      case LocalWitnesses =>
        val body = p(x, y)
        (List(predicate -> Equals(x, y)), forall(x, exists(y, body)), exists(y, forall(x, body)))

      case TwoPredicateWitnesses =>
        val target = f(x)
        val witnesses = And(And(Neg(Equals(x, target)), p(x)), p(target))
        (List(function -> DInt(1), predicate -> Less(x, DInt(2))),
          exists(x, witnesses), forall(x, p(x)))

      case UndoMove =>
        val undo = forall(x, Equals(f(f(x)), x))
        val identity = forall(x, Equals(f(x), x))
        (List(function -> Minus(DInt(1), x)), undo, identity)
    }

    val sig = FOLSignature(definitions.map(_._1))
    val size = if (family == TwoPredicateWitnesses) 3 else 2
    val model = FOLFiniteModel(size, definitions.map((sym, body) => interpretation(sym, body)))
    FOL.wff(sig, Nil, a)
    FOL.wff(sig, Nil, b)
    FOL.wfm(sig, model)
    require(FOL.interpret(model, Context(), a).asBool && !FOL.interpret(model, Context(), b).asBool,
      "Paired B2 example must make A true and B false")
    FOLProblem(sig, model, a, showModel = false, secondFormula = Some(b))
  }

  private def generateSignature(): FOLSignature = {
    // Keep 3-4 symbols total, including at least one non-nullary function and
    // one predicate. Constants are optional and count as zero-arity functions.
    val total = Generator.chooseInt(3, 4)
    val constantCount = Generator.chooseInt(0, total - 2)
    // At most two predicates leaves room to repeat one in a short formula.
    val functionCount = Generator.chooseInt(math.max(1, total - constantCount - 2), total - constantCount - 1)
    val predicateCount = total - constantCount - functionCount
    def names(pool: List[String], count: Int): List[String] = Random.shuffle(pool).take(count).sorted
    val constants = names(List("a", "b", "c"), constantCount).map(n => FOLSym(n, 0, predicate = false))
    val functions = names(functionNames, functionCount).map(n => FOLSym(n, Generator.chooseInt(1, 2), predicate = false))
    val predicates = names(predicateNames, predicateCount).map(n => FOLSym(n, Generator.chooseInt(1, 2), predicate = true))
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

  private val x = Var("x")

  private def constants(sig: FOLSignature): List[Expr] =
    sig.syms.collect { case FOLSym(name, 0, false) => AbstractFunSym(name)() }

  private def functions(sig: FOLSignature): List[FOLSym] =
    sig.syms.filter(s => !s.predicate && s.arity > 0)

  private def predicates(sig: FOLSignature): List[FOLSym] = sig.syms.filter(_.predicate)

  private def shallowTerm(sig: FOLSignature, leaves: List[Expr]): Expr = {
    def leaf() = Generator.choose(leaves)
    if (Generator.chooseBoolean(0.45)) leaf()
    else {
      val f = Generator.choose(functions(sig))
      AbstractFunSym(f.name)(List.fill(f.arity)(leaf())*)
    }
  }
}
