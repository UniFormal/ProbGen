package info.kwarc.probgen

import scala.util.control.NonFatal

/** Exam-style declarations. Arithmetic is deliberately restricted to total,
  * integer-valued operations (mod additionally requires a positive divisor).
  */
object FOLModelInput {
  private val declaration = """I\s*\(\s*([A-Za-z][A-Za-z0-9_']*)\s*\)\s*(?:\(([^()]*)\))?""".r
  private val name = "[A-Za-z][A-Za-z0-9_']*"
  private def fail(message: String): Nothing = throw FOL.Illformed(message)
  private def expression(text: String): Expr = ExprParser.parseExpr(text) match {
    case Right(e) => e
    case Left(message) => fail(message)
  }
  private def integer(expr: Expr): Int = expr match {
    case Lit(i: Int, DInt) => i
    case _ => fail("universe elements and predicate-set entries must be integer literals")
  }
  private def entries(expr: Expr): List[Expr] = expr match {
    case FinSet(items) => items.toList
    case _ => fail("use a finite set written as {...}")
  }

  def parse(input: String, sig: FOLSignature): Either[String, FOLFiniteModel] = try {
    val declarations = input.split("[;\r\n]+").toList.map(_.trim).filter(_.nonEmpty).map { line =>
      val separator = line.indexOf('=')
      if (separator < 0) fail("each declaration needs '='; use D = {...}; I(f)(x) = ...; I(p) = {...}")
      (line.take(separator).trim, line.drop(separator + 1).trim)
    }
    val domains = declarations.filter(_._1 == "D")
    if (domains.size != 1) fail("give exactly one universe declaration: D = {...}")
    val universe = entries(expression(domains.head._2)).map(integer)
    if (universe.isEmpty) fail("the universe must be nonempty")
    if (universe.distinct.size != universe.size) fail("the universe contains duplicate elements")
    val intps = declarations.filterNot(_._1 == "D").map { case (left, right) =>
      left match {
        case declaration(n, parameters) =>
          val sym = sig.syms.find(_.name == n).getOrElse(fail(s"'$n' is not a symbol of the formula's signature"))
          expression(right) match {
            case FinSet(items) if sym.predicate =>
              if (sym.arity == 0) fail(s"Give I($n) = true or I($n) = false for a nullary predicate.")
              if (parameters != null)
                fail(s"Remove the parameters when defining a predicate by a set. Write I($n) = $right. With parameters, use a Boolean expression on the right.")
              relation(sym, items.toList, universe)
            case FinSet(_) =>
              fail(s"I($n) is a function. Its definition must return one integer from D for each input.")
            case body =>
              val vars = Option(parameters).toList.flatMap(_.split(",", -1).toList.map(_.trim)) match {
                case List("") => Nil
                case vs => vs
              }
              if (vars.exists(v => !v.matches(name))) fail(s"I($n) has an invalid parameter name")
              FOLSymIntp(n, vars, normalize(body))
          }
        case _ => fail("use exam notation: I(f)(x) = ... or I(p) = {...}")
      }
    }
    val model = FOLFiniteModel(universe, intps)
    FOL.wfm(sig, model)
    Right(model)
  } catch {
    case FOL.Illformed(message) => Left(message)
    case NonFatal(_) => Left("The model could not be read. Use D = {...}; I(f)(x) = ...; I(p) = {...}.")
  }

  private def relation(sym: FOLSym, items: List[Expr], universe: List[Int]): FOLSymIntp = {
    val vars = List.tabulate(sym.arity)(i => s"x${i + 1}")
    val tuples = items.map { item =>
      val tuple = if (sym.arity == 1) List(integer(item)) else item match {
        case Tuple(args) if args.size == sym.arity => args.toList.map(integer)
        case _ => fail(s"I(${sym.name}) must contain tuples of length ${sym.arity}")
      }
      tuple.find(v => !universe.contains(v)).foreach(v => fail(s"I(${sym.name}) contains $v, which is not in D"))
      tuple
    }
    val alternatives: List[Expr] = tuples.distinct.map { tuple =>
      vars.zip(tuple).map((v, i) => Equals(Var(v), DInt(i)): Expr)
        .reduce((a, b) => And(a, b))
    }
    val body = alternatives.reduceOption((a, b) => Or(a, b)).getOrElse(DBool(false))
    FOLSymIntp(sym.name, vars, body)
  }

  /** The shared parser represents min/max as ordinary named applications. */
  private def normalize(expr: Expr): Expr = expr match {
    case OperApply(FunApply, args) if args.nonEmpty => args.head match {
      case Var("min") => Min(args.tail.map(normalize)*)
      case Var("max") => Max(args.tail.map(normalize)*)
      case _ => fail("only min(...) and max(...) function calls are supported in interpretations")
    }
    case OperApply(op, args) => OperApply(op, args.map(normalize))
    case other => other
  }

  /** Static checks also inspect branches that Boolean evaluation might skip. */
  def checkBody(body: Expr, vars: List[String], predicate: Boolean): Unit = {
    def kind(e: Expr): Boolean = e match { // true means Boolean, false means integer
      case Lit(_: Int, DInt) => false
      case Lit(_: Boolean, DBool) => true
      case Var(v) =>
        if (!vars.contains(v)) fail(s"variable $v is not an interpretation parameter")
        false
      case OperApply(op, args) =>
        val (inputsBoolean, resultBoolean, validArity) = op match {
          case Plus | Times | Min | Max => (false, false, args.size >= 2)
          case Minus | Mod => (false, false, args.size == 2)
          case Equals | NotEquals | Less | LessEq => (false, true, args.size >= 2)
          case And | Or => (true, true, args.size >= 2)
          case Implies => (true, true, args.size == 2)
          case Neg => (true, true, args.size == 1)
          case _ => fail("unsupported operation; use +, -, *, mod, min, max, comparisons, not, and, or, ->")
        }
        if (!validArity) fail("an operation has the wrong number of arguments")
        if (args.map(kind).exists(_ != inputsBoolean)) fail("an operation mixes integers and truth values")
        resultBoolean
      case _ => fail("only integer arithmetic and Boolean expressions are supported in interpretation bodies")
    }
    if (kind(body) != predicate)
      fail(if (predicate) "a predicate interpretation must return a truth value" else "a function interpretation must return an integer")
  }

  private enum Value {
    case Number(n: BigInt)
    case Truth(b: Boolean)
  }
  /** Exact intermediate arithmetic prevents machine-integer wraparound from
    * accidentally making an out-of-universe function appear valid.
    */
  def evaluate(body: Expr, ctx: Context): Lit = {
    import Value.*
    def number(e: Expr): BigInt = run(e) match {
      case Number(n) => n
      case _ => fail("expected an integer")
    }
    def truth(e: Expr): Boolean = run(e) match {
      case Truth(b) => b
      case _ => fail("expected a truth value")
    }
    def run(e: Expr): Value = e match {
      case Lit(i: Int, DInt) => Number(BigInt(i))
      case Lit(b: Boolean, DBool) => Truth(b)
      case Var(v) => Number(BigInt(ctx(v).asInstanceOf[Lit].asInt))
      case OperApply(op, args) => op match {
        case Plus => Number(args.map(number).sum)
        case Times => Number(args.map(number).product)
        case Minus => Number(number(args(0)) - number(args(1)))
        case Min => Number(args.map(number).min)
        case Max => Number(args.map(number).max)
        case Mod =>
          val divisor = number(args(1))
          if (divisor <= 0) fail("mod requires a positive divisor")
          Number(number(args(0)).mod(divisor))
        case Equals | NotEquals | Less | LessEq =>
          val ns = args.map(number)
          val result = op match {
            case Equals => ns.distinct.size == 1
            case NotEquals => ns.distinct.size == ns.size
            case Less => ns.zip(ns.tail).forall((a, b) => a < b)
            case _ => ns.zip(ns.tail).forall((a, b) => a <= b)
          }
          Truth(result)
        case And => Truth(args.map(truth).forall(identity))
        case Or => Truth(args.map(truth).exists(identity))
        case Neg => Truth(!truth(args.head))
        case Implies =>
          val values = args.map(truth)
          Truth(!values(0) || values(1))
        case _ => fail("unsupported operation in interpretation")
      }
      case _ => fail("unsupported interpretation expression")
    }
    run(body) match {
      case Number(n) if n.isValidInt => DInt(n.toInt)
      case Number(n) => fail(s"integer result $n is outside the supported integer range")
      case Truth(b) => DBool(b)
    }
  }

  def grade(input: String, sig: FOLSignature, formula: Expr, expected: Boolean): CheckResult =
    gradeModel(input, sig) { model =>
      val actual = FOL.interpret(model, Context(), formula).asBool
      if (actual == expected) Correct()
      else PartiallyCorrect(0.5, s"The model is well formed and makes the formula $actual. It should make the formula $expected.")
    }

  def gradePair(input: String, sig: FOLSignature, a: Expr, b: Expr): CheckResult =
    gradeModel(input, sig) { model =>
      val aIsTrue = FOL.interpret(model, Context(), a).asBool
      val bIsFalse = !FOL.interpret(model, Context(), b).asBool
      // Three points for a well-formed model and two per satisfied condition.
      (aIsTrue, bIsFalse) match {
        case (true, true) => Correct()
        case (false, true) => PartiallyCorrect(5.0 / 7, "The model makes B false, but it also makes A false.")
        case (true, false) => PartiallyCorrect(5.0 / 7, "The model makes A true, but it also makes B true.")
        case (false, false) => PartiallyCorrect(3.0 / 7, "The model makes A false and B true.")
      }
    }

  private def gradeModel(input: String, sig: FOLSignature)(check: FOLFiniteModel => CheckResult): CheckResult =
    Grader.onParsed(parse(input, sig).left.map(Html.esc)) { model =>
      try check(model)
      catch { case NonFatal(e) => Incorrect(Html.esc(Option(e.getMessage).getOrElse("The formula could not be evaluated."))) }
    }
}
