package info.kwarc.probgen

import SText._
import Relations.{Rel, pair}
import RelProperty.*

/** properties of relations and functions on small finite sets, as in the SMAI exercises */
case class RelationsProblem() extends Problem[RelationsProblem] {

  private val base = List(1, 2, 3)
  private val A = Var("A")
  private val R = Var("R")
  private val S = Var("S")
  private def set(xs: Iterable[Int]): Expr = FinSet(xs.toList.sorted.map(DInt(_))*)
  private def is(p: RelProperty) = p.word

  def intro() =
    x"A ${Words.relation} is given as the set of its pairs, e.g. ${InSet(Tuple(DInt(1), DInt(2)), R)} means that 1 is related to 2." +
      x" Pairs may be typed as (1, 2). Unless stated otherwise, ${Equals(A, set(base))}."

  /** for each answer that is not right, why it is not */
  private def fromFailures(total: Int, failures: List[String]): CheckResult =
    if (failures.isEmpty) Correct()
    else {
      val frac = (total - failures.length).toDouble / total
      val hint = failures.mkString(" ")
      if (frac <= 0) Incorrect(hint) else PartiallyCorrect(frac, hint)
    }

  object properties extends Subproblem("props", 3, 3) {
    var r: Rel = Set.empty
    override def init() = {
      // first a combination of properties, then a relation with it, so that all combinations are equally likely
      val byProfile = Relations.on(base).filter(r => r.size >= 2 && r.size <= 7)
        .groupBy(r => RelProperty.values.toList.map(_.holds(base, r)))
      r = Generator.choose(Generator.choose(byProfile.values.toList))
    }
    private def boxes: List[(SText, Boolean)] =
      List(Reflexive, Symmetric, Antisymmetric, Transitive).map(p => (x"${R} is ${is(p)}", p.holds(base, r))) ++ List(
        (x"${R} is an ${Words.equivalenceRelation}", RelProperty.isEquivalence(base, r)),
        (x"${R} is a ${Words.partialOrder}", RelProperty.isPartialOrder(base, r)))
    override def answerHint = "T or F for each box, in order, e.g. T, F, F, T, F, F"
    override def grader = Some(BoolSeqGrader(boxes.map(_._2)))
    def question() =
      x"Let ${Equals(R, Relations.toExpr(r))} be a relation on ${A}. Check the boxes that are true.\n" +
        SChoices(boxes.map((t, _) => (t, None)))
    def solution() = SChoices(boxes.map((t, b) => (t, Some(b))))
  }

  object operation extends Subproblem("relop", 2, 2) {
    var r: Rel = Set.empty
    var s: Rel = Set.empty
    var op: RelOperation = RelOperation.composition
    override def init() = {
      op = Generator.choose(List(RelOperation.composition, RelOperation.composition, RelOperation.converse))
      while ({
        r = Relations.random(base, 2, 4); s = Relations.random(base, 2, 4)
        result.size < 2
      }) ()
    }
    private def result = op.compute(base, r, s)
    override def answerHint = "a set of pairs, e.g. {(1, 2), (3, 1)}"
    override def grader = Some(ExprSetGrader(Relations.pairs(result), "pair"))
    def question() =
      if (op.unary) x"Let ${Equals(R, Relations.toExpr(r))}. Give its ${Words.converse} ${Converse(R)}."
      else x"Let ${Equals(R, Relations.toExpr(r))} and ${Equals(S, Relations.toExpr(s))}." +
        x" Give the ${Words.composition} ${Compose(S, R)}, which applies ${R} first and then ${S}."
    def solution() = x"${Equals(op.expr(A, R, S), Relations.toExpr(result))}"
  }

  object giveRelation extends Subproblem("giverel", 2, 3) {
    var wanted: List[RelProperty] = List(Reflexive)
    var unwanted: RelProperty = Symmetric
    private def fits(r: Rel) = wanted.forall(_.holds(base, r)) && !unwanted.holds(base, r)
    override def init() = while ({
      wanted = Generator.chooseSome(RelProperty.values.toList, 1, 2, false).sortBy(_.ordinal)
      unwanted = Generator.choose(RelProperty.values.toList.diff(wanted))
      !Relations.on(base).exists(fits)
    }) ()
    private def example = Relations.on(base).filter(fits).minBy(r => (r.isEmpty, r.size, r.toList.sorted.toString))
    override def answerHint = "a set of pairs, e.g. {(1, 1), (1, 2)} (or {} for the empty relation)"
    override def grader = Some(input => Grader.onParsed(Relations.parse(input, base)) { r =>
      val missing = wanted.flatMap(p => p.violation(base, r).map(why => s"It is not ${p.word.text}: $why."))
      val extra = if (unwanted.holds(base, r)) List(s"It is ${unwanted.word.text}, but it should not be.") else Nil
      fromFailures(wanted.length + 1, missing ++ extra)
    })
    def question() = {
      val props = wanted.map(p => is(p): SText).reduce((p, q) => x"$p and $q")
      x"Give a relation ${R} on ${A} that is $props but not ${is(unwanted)}."
    }
    def solution() = x"For example ${Equals(R, Relations.toExpr(example))}."
  }

  object giveFunction extends Subproblem("givefun", 2, 3) {
    var injective = true
    var surjective = false
    var dom: List[Int] = Nil
    var cod: List[String] = Nil
    override def init() = {
      injective = Generator.chooseBoolean(0.5); surjective = Generator.chooseBoolean(0.5)
      val (m, n) = (injective, surjective) match {
        case (true, false) => val m = Generator.chooseInt(2, 3); (m, m + 1)
        case (false, true) => val m = Generator.chooseInt(3, 4); (m, m - 1)
        case (true, true) => (3, 3)
        case (false, false) => (3, Generator.chooseInt(2, 3))
      }
      dom = Range(1, m + 1).toList
      cod = List("a", "b", "c", "d").take(n)
    }
    /** injective: 1, 2, ... to a, b, ...; otherwise all from the last one on to the same value */
    private def example = dom.map(x => x -> (if (injective) cod(x - 1) else cod(Math.min(x - 1, if (surjective) cod.length - 1 else 0))))
    private def describe = (injective, surjective) match {
      case (true, true) => x"${Words.bijective}"
      case (true, false) => x"${Words.injective} but not ${Words.surjective}"
      case (false, true) => x"${Words.surjective} but not ${Words.injective}"
      case (false, false) => x"neither ${Words.injective} nor ${Words.surjective}"
    }
    private def check(f: List[(String, String)]): CheckResult = {
      val domS = dom.map(_.toString)
      f.find((x, y) => !domS.contains(x) || !cod.contains(y)) match {
        case Some((x, y)) => return Incorrect(s"${pair(x, y)} is not in <i>A</i> × <i>B</i>.")
        case None =>
      }
      val values = domS.map(x => x -> f.filter(_._1 == x).map(_._2).distinct)
      values.collectFirst {
        case (x, Nil) => s"there is no pair for $x."
        case (x, ys) if ys.length > 1 => s"$x is paired with ${ys.mkString(" and ")}."
      } match {
        case Some(why) => return Incorrect(s"That is not a function from <i>A</i> to <i>B</i>: $why")
        case None =>
      }
      val fx = values.map((x, ys) => x -> ys.head)
      val clash = fx.combinations(2).collectFirst { case List((x, y), (x2, y2)) if y == y2 => s"f($x) = f($x2) = $y" }
      val unused = cod.find(y => !fx.exists(_._2 == y)).map(y => s"$y is not a value")
      def compare(name: String, wanted: Boolean, counter: Option[String]) =
        if (wanted) counter.map(c => s"It is not $name: $c.") else if (counter.isEmpty) Some(s"It is $name, but it should not be.") else None
      fromFailures(2, compare("injective", injective, clash).toList ++ compare("surjective", surjective, unused).toList)
    }
    override def answerHint = "a set of pairs, e.g. {(1, a), (2, b)}"
    override def grader = Some(input => Grader.onParsed(Relations.parsePairs(input))(check))
    def question() =
      x"Give a ${Words.function} from ${Equals(A, set(dom))} to ${Equals(Var("B"), FinSet(cod.map(Var(_))*))} that is $describe." +
        x" Write it as the set of its pairs ${Tuple(Var("x"), FunApply(Var("f"), Var("x")))}."
    def solution() = x"For example ${FinSet(example.map((x, y) => Tuple(DInt(x), Var(y)))*)}."
  }

  object quotient extends Subproblem("quotient", 2, 2) {
    var elements: List[Int] = Nil
    var k = 0 // the relation is "same remainder modulo k", or given by its pairs if k == 0
    var r: Rel = Set.empty
    override def init() = while ({
      if (Generator.chooseBoolean(0.5)) {
        k = Generator.chooseInt(2, 4)
        elements = Generator.chooseSome(Range(1, 16).toList, 6, 7, false).sorted
        r = for (x <- elements.toSet; y <- elements if x % k == y % k) yield (x, y)
      } else {
        k = 0
        elements = Range(1, Generator.chooseInt(4, 5) + 1).toList
        val block = elements.map(x => x -> Generator.chooseInt(1, 3)).toMap
        r = for (x <- elements.toSet; y <- elements if block(x) == block(y)) yield (x, y)
      }
      val n = classes.size
      n < 2 || n == elements.length || (k == 0 && r.size > 11)
    }) ()
    private def classes = Relations.classes(elements, r)
    override def answerHint = "a set of sets, e.g. {{1, 3}, {2}}"
    override def grader = Some(ExprSetGrader(classes.map(set), Words.equivalenceClass.text))
    def question() = {
      val (n, m) = (Var("n"), Var("m"))
      val relation =
        if (k > 0) x"${InSet(Tuple(n, m), R)} if and only if ${Equals(Mod(n, DInt(k)), Mod(m, DInt(k)))}"
        else x"${Equals(R, Relations.toExpr(r))}"
      x"Let ${Equals(S, set(elements))} and let ${R} be the ${Words.equivalenceRelation} on ${S} with $relation." +
        x" Give the ${Words.quotientSet} ${QuotientSet(S, R)}, i.e. the set of the ${Words.equivalenceClass.s}."
    }
    def solution() = x"${Equals(QuotientSet(S, R), FinSet(classes.toList.map(set).sortBy(_.toString)*))}"
  }

  object closure extends Subproblem("closure", 2, 2) {
    var statements: List[(RelProperty, RelOperation)] = Nil
    private def truth(p: RelProperty, op: RelOperation) = RelOperation.preserves((p, op.name))
    override def init() = while ({
      val all = for (p <- RelProperty.values.toList; op <- RelOperation.all) yield (p, op)
      statements = Generator.chooseSome(all, 4, 4, false)
      statements.map(truth).distinct.length < 2
    }) ()
    private def statement(p: RelProperty, op: RelOperation): SText =
      if (op.unary) x"If ${R} is ${is(p)}, then ${op.expr(A, R, S)} is ${is(p)}."
      else x"If ${R} and ${S} are ${is(p)}, then ${op.expr(A, R, S)} is ${is(p)}."
    override def answerHint = "T or F for each box, in order, e.g. T, F, F, T"
    override def grader = Some(BoolSeqGrader(statements.map(truth)))
    def question() =
      x"Let ${A} be any set with at least two elements and ${R}, ${S} relations on ${A}. Which statements are always true?\n" +
        SChoices(statements.map((p, op) => (statement(p, op), None)))
    def solution() = SChoices(statements.map((p, op) => (statement(p, op), Some(truth(p, op)))))
  }

  GroupConstraint(1, 1, properties)
  GroupConstraint(1, 1, operation)
  GroupConstraint(1, 1, giveRelation)
  GroupConstraint(1, 1, giveFunction)
  GroupConstraint(1, 1, quotient)
  GroupConstraint(1, 1, closure)
}
