package info.kwarc.probgen

/* We define FOL-signatures and (finite) models.
   For terms/formulas, we reuse the Expr data structures, because those already subsume FOL.
   But the FOL.wff methods allow only the usual the subset that corresponds to FOL syntax.
   This allows future variants where FOL is enriched with some concrete domains.
 */

/** a symbol in a signature */
case class FOLSym(name: String, arity: Int, predicate: Boolean)
/** a signature */
case class FOLSignature(syms: List[FOLSym]) {
  def names = syms.map(_.name)
}

/** the interpretation of a symbol in a model I: I(name)(vars) = body
  * interpretations are given as arbitrary functions in the semantics (= the Expr data structure),
  * predicates are interpreted as Boolean-valued functions, not as relations.
  * FOL.wff checks if a finite model is well-formed by evaluating the function for all arguments and
  * checking that the result is in the universe/a Boolean.
  */
case class FOLSymIntp(name: String, vars: List[String], body: Expr)
/** A finite model with an explicit integer universe. */
case class FOLFiniteModel(universe: List[Int], intps: List[FOLSymIntp]) {
  def size = universe.size
  def names = intps.map(_.name)
  def apply(n: String) = intps.find(_.name == n).get
}
object FOLFiniteModel {
  /** Convenience constructor for generated universes {0,...,size-1}. */
  def apply(size: Int, intps: List[FOLSymIntp]): FOLFiniteModel =
    FOLFiniteModel((0 until size).toList, intps)
}

object FOL {
  case class Illformed(msg: String) extends Exception(msg)
  type Ctx = List[String]
  def wfs(sig: FOLSignature): Unit = {
    val ns = sig.names
    if (ns.distinct.length != ns.length) throw Illformed("symbol names not unique")
    sig.syms.foreach {s => if (s.arity < 0) throw Illformed(s"arity of ${s.name} must not be negative")}
  }
  def wft(sig: FOLSignature, ctx: Ctx, tm: Expr): Unit = tm match {
    case Var(n) => if (!ctx.contains(n)) throw Illformed(s"variable $n is not in scope")
    case OperApply(AbstractFunSym(n),args) =>
      sig.syms.find(s => s.name == n) match {
        case None => throw Illformed(s"no function symbol $n is declared in the signature")
        case Some(sym) =>
          if (sym.predicate) throw Illformed(s"$n is a predicate symbol, not a function symbol")
          if (sym.arity != args.length) throw Illformed(s"$n must take ${sym.arity} arguments")
          args.foreach {a => wft(sig,ctx,a)}
      }
    case OperApply(AbstractPredSym(n), _) =>
      throw Illformed(s"$n is a predicate symbol and cannot be used as an individual term")
    case _ => throw Illformed("expected an individual variable or a function applied to individual terms")
  }
  def wff(sig: FOLSignature, ctx: Ctx, fm: Expr): Unit = fm match {
    case OperApply(Equals,Seq(l,r)) =>
      wft(sig,ctx,l)
      wft(sig,ctx,r)
    case Lit(_,DBool) =>
    case OperApply(And|Or|Implies, Seq(l,r)) =>
      wff(sig,ctx,l)
      wff(sig,ctx,r)
    case OperApply(Neg, Seq(l)) =>
      wff(sig,ctx,l)
    case OperApply(AbstractPredSym(n),args) =>
      sig.syms.find(s => s.name == n) match {
        case None => throw Illformed(s"no predicate symbol $n is declared in the signature")
        case Some(sym) =>
          if (!sym.predicate) throw Illformed(s"$n is a function symbol, not a predicate symbol")
          if (sym.arity != args.length) throw Illformed(s"$n must take ${sym.arity} arguments")
          args.foreach {a => wft(sig,ctx,a)}
      }
    case QuantifiedForm(_,n,AbstractDomain,b) => wff(sig, n::ctx, b)
    case OperApply(AbstractFunSym(n), _) =>
      throw Illformed(s"$n is a function symbol; use it in a predicate or equality to form a formula")
    case _ => throw Illformed("expected a predicate, equality, truth value, logical connective, or quantifier")
  }

  /** Signature symbols actually occurring in an expression; variables do not count. */
  def usedSymbols(expr: Expr): Set[String] = expr match {
    case OperApply(AbstractFunSym(name), args) => args.flatMap(usedSymbols).toSet + name
    case OperApply(AbstractPredSym(name), args) => args.flatMap(usedSymbols).toSet + name
    case OperApply(_, args) => args.flatMap(usedSymbols).toSet
    case QuantifiedForm(_, _, _, body) => usedSymbols(body)
    case _ => Set.empty
  }

  def generateIntAssignments(vars: List[String], mod: FOLFiniteModel): List[Context] = {
    vars match {
      case Nil => List(Context())
      case v::vs =>
        val as = generateIntAssignments(vs, mod)
        mod.universe.flatMap {i => as.map(a => a(v -> i))}
    }
  }

  def wfm(sig: FOLSignature, mod: FOLFiniteModel) = {
    wfs(sig)
    if (mod.universe.isEmpty) throw Illformed("the universe must be nonempty")
    if (mod.universe.distinct.size != mod.size) throw Illformed("the universe contains duplicate elements")
    val syms = sig.syms.sortBy(_.name)
    val intps = mod.intps.sortBy(_.name)
    if (syms.map(_.name) != intps.map(_.name))
      throw Illformed("a model must provide exactly one interpretation for every symbol of the signature")
    (syms zip intps).foreach {case (sym,intp) =>
      if (sym.arity != intp.vars.length)
        throw Illformed(s"I(${sym.name}) must take ${sym.arity} arguments")
      if (intp.vars.distinct.size != intp.vars.size)
        throw Illformed(s"I(${sym.name}) has duplicate parameters")
      FOLModelInput.checkBody(intp.body, intp.vars, sym.predicate)
      if (BigInt(mod.size).pow(sym.arity) > 100000)
        throw Illformed("this model has too many input tuples to check interactively")
      val as = generateIntAssignments(intp.vars,mod)
      as.foreach {a =>
        val input = intp.vars.map(v => a(v).asInstanceOf[Lit].asInt).mkString("(", ",", ")")
        val label = s"I(${sym.name})" + (if (intp.vars.isEmpty) "" else input)
        val b = try { FOLModelInput.evaluate(intp.body, a) }
          catch { case scala.util.control.NonFatal(e) => throw Illformed(s"$label: ${Option(e.getMessage).getOrElse("evaluation failed")}") }
        if (!sym.predicate) b match {
          case Lit(i: Int,DInt) =>
            if (!mod.universe.contains(i))
              throw Illformed(s"$label = $i is not in D = ${mod.universe.mkString("{", ",", "}")}")
          case _ =>
              throw Illformed(s"the interpretation of ${sym.name} is not an integer and thus not in the universe")
        } else b match {
          case Lit(_,DBool) =>
          case _ =>
            throw Illformed(s"the interpretation of ${sym.name} is not a Boolean")
        }
      }
    }
  }

  def interpret(mod: FOLFiniteModel, ass: Context, tm: Expr): Lit = tm match {
    case Var(n) => ass(n).asInstanceOf[Lit]
    case OperApply(AbstractFunSym(f),args) =>
      val argsI = interpret(mod, ass, args)
      val fI = mod(f)
      FOLModelInput.evaluate(fI.body, Context(fI.vars.zip(argsI)))
    case l: Lit => l
    case OperApply(conn: COper, args) =>
      val argsI = args.map(a => interpret(mod,ass,a))
      Evaluator(conn(argsI*))(using Context())
    case OperApply(Equals, Seq(l,r)) =>
      val lI = interpret(mod,ass,l)
      val rI = interpret(mod,ass,r)
      Evaluator(Equals(lI,rI))(using Context())
    case OperApply(AbstractPredSym(p),args) =>
      val argsI = interpret(mod, ass, args)
      val pI = mod(p)
      FOLModelInput.evaluate(pI.body, Context(pI.vars.zip(argsI)))
    case QuantifiedForm(u,n,AbstractDomain, bd) =>
      val assNs = mod.universe.map(i => ass(n->i))
      val iN: Context => Boolean = a => interpret(mod, a, bd).asBool
      val b = if (u) assNs.forall(iN) else assNs.exists(iN)
      DBool(b)
  }
  def interpret(mod: FOLFiniteModel, ass: Context, tms: Seq[Expr]): Seq[Lit] = tms.map(t => interpret(mod,ass,t))

  def satisfyingElements(mod: FOLFiniteModel, variable: String, formula: Expr): List[Int] =
    mod.universe.filter(value => interpret(mod, Context(variable -> value), formula).asBool)
}
