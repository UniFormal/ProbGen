package info.kwarc.probgen

/** binary relations on a small finite set, as sets of pairs */
object Relations {
  type Rel = Set[(Int, Int)]

  def square(a: Seq[Int]): Rel = (for (x <- a; y <- a) yield (x, y)).toSet

  /** all relations on a; there are 2^(n*n) of them, so only for n <= 3 */
  def on(a: Seq[Int]): List[Rel] = square(a).subsets().toList

  def random(a: Seq[Int], min: Int, max: Int): Rel = Generator.chooseSome(square(a).toList, min, max, false).toSet

  /** S ∘ R: first R, then S */
  def compose(s: Rel, r: Rel): Rel = for ((x, y) <- r; (y2, z) <- s if y == y2) yield (x, z)

  def converse(r: Rel): Rel = r.map(_.swap)

  def classes(a: Seq[Int], r: Rel): Set[Set[Int]] = a.map(x => a.filter(y => r((x, y))).toSet).toSet

  def pair(x: Any, y: Any): String = s"<code>($x, $y)</code>"

  def pairs(r: Rel): List[Expr] = r.toList.sorted.map((x, y) => Tuple(DInt(x), DInt(y)))
  def toExpr(r: Rel): Expr = FinSet(pairs(r)*)

  /** a set of pairs as typed, e.g. {(1, a), (2, b)}, with the elements as written */
  def parsePairs(input: String): Either[String, List[(String, String)]] =
    ExprParser.parseExprList(input).flatMap(items => Grader.sequence(items) {
      case Tuple(Seq(x, y)) => Right((ExprCompare.show(x), ExprCompare.show(y)))
      case e => Left(s"<code>${Html.esc(ExprCompare.show(e))}</code> is not a pair; write pairs as (1, 2).")
    })

  /** a relation on a as typed */
  def parse(input: String, a: Seq[Int]): Either[String, Rel] =
    parsePairs(input).flatMap(ps => Grader.sequence(ps) { (x, y) =>
      (x.toIntOption.filter(a.contains), y.toIntOption.filter(a.contains)) match {
        case (Some(i), Some(j)) => Right((i, j))
        case _ => Left(s"${pair(x, y)} is not a pair of elements of ${a.mkString("{", ", ", "}")}.")
      }
    }).map(_.toSet)
}

import Relations.{Rel, pair}

enum RelProperty(val word: DefinedWord) {
  case Reflexive extends RelProperty(Words.reflexive)
  case Irreflexive extends RelProperty(Words.irreflexive)
  case Symmetric extends RelProperty(Words.symmetric)
  case Antisymmetric extends RelProperty(Words.antisymmetric)
  case Transitive extends RelProperty(Words.transitive)

  /** why r does not have this property on a, if it does not */
  def violation(a: Seq[Int], r: Rel): Option[String] = {
    val ps = r.toList.sorted
    this match {
      case Reflexive => a.find(x => !r((x, x))).map(x => s"${pair(x, x)} is missing")
      case Irreflexive => a.find(x => r((x, x))).map(x => s"${pair(x, x)} is in it")
      case Symmetric => ps.find(p => !r(p.swap)).map((x, y) => s"${pair(x, y)} is in it, but ${pair(y, x)} is not")
      case Antisymmetric => ps.find((x, y) => x != y && r((y, x))).map((x, y) => s"${pair(x, y)} and ${pair(y, x)} are both in it")
      case Transitive =>
        ps.flatMap((x, y) => ps.collect { case (`y`, z) if !r((x, z)) => (x, y, z) }).headOption
          .map((x, y, z) => s"${pair(x, y)} and ${pair(y, z)} are in it, but ${pair(x, z)} is not")
    }
  }

  def holds(a: Seq[Int], r: Rel): Boolean = violation(a, r).isEmpty
}

object RelProperty {
  def isEquivalence(a: Seq[Int], r: Rel) = List(Reflexive, Symmetric, Transitive).forall(_.holds(a, r))
  def isPartialOrder(a: Seq[Int], r: Rel) = List(Reflexive, Antisymmetric, Transitive).forall(_.holds(a, r))
}

/** an operation on relations R, S on a set A; the unary ones ignore S */
case class RelOperation(name: String, unary: Boolean, compute: (Seq[Int], Rel, Rel) => Rel, expr: (Expr, Expr, Expr) => Expr)

object RelOperation {
  val union = RelOperation("union", false, (_, r, s) => r union s, (_, r, s) => Union(r, s))
  val intersection = RelOperation("intersection", false, (_, r, s) => r intersect s, (_, r, s) => Intersection(r, s))
  val difference = RelOperation("difference", false, (_, r, s) => r diff s, (_, r, s) => SetDiff(r, s))
  val composition = RelOperation("composition", false, (_, r, s) => Relations.compose(s, r), (_, r, s) => Compose(s, r))
  val converse = RelOperation("converse", true, (_, r, _) => Relations.converse(r), (_, r, _) => Converse(r))
  val complement = RelOperation("complement", true, (a, r, _) => Relations.square(a) diff r, (a, r, _) => SetDiff(Cart(a, a), r))
  val all = List(union, intersection, difference, composition, converse, complement)

  import RelProperty.*

  /** whether the operation keeps the property, on every set with at least two elements;
    * RelationsTest checks this table by brute force */
  val preserves: Map[(RelProperty, String), Boolean] = {
    val ops = all.map(_.name)
    def row(p: RelProperty, values: Boolean*) = ops.zip(values).map((o, v) => (p, o) -> v)
    //                  union  inters difference compos converse complement
    (row(Reflexive,     true,  true,  false,     true,  true,    false) ++
     row(Irreflexive,   true,  true,  true,      false, true,    false) ++
     row(Symmetric,     true,  true,  true,      false, true,    true) ++
     row(Antisymmetric, false, true,  true,      false, true,    false) ++
     row(Transitive,    false, true,  false,     false, true,    false)).toMap
  }
}
