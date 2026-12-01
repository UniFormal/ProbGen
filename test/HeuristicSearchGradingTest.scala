package info.kwarc.probgen

import org.scalatest.funsuite.AnyFunSuite

/** Generated model answers, common input formats, and search regressions. */
class HeuristicSearchGradingTest extends AnyFunSuite {
  private val problems = List.fill(60)(HeuristicSearchProblemGenerator.make())

  test("generated graphs have three goal paths, positive costs, and admissible heuristics") {
    for (p <- problems) {
      val graph = p.graph
      val goal = graph.nodes.last.name
      def pathCosts(name: String): List[Int] =
        if (name == goal) List(0)
        else graph.edges.filter(_.from == name).flatMap(e => pathCosts(e.to).map(_ + e.cost.get))
      assert(pathCosts(graph.root).size >= 3)
      assert(graph.edges.forall(_.cost.exists((1 to 8).contains)))
      assert(graph.nodes.last.heuristic.contains(0))
      assert(graph.nodes.forall { n =>
        val exact = pathCosts(n.name).minOption
        graph.minimumCostsToGoal(n.name) == exact && exact.forall(n.heuristic.get <= _)
      })
    }
  }

  test("search answers accept compact letters, commas, lowercase, and whitespace") {
    for (p <- problems; q <- p.questions) {
      val expected = q.expected
      assert(expected.distinct == expected && !expected.contains("A"))
      assert(expected.size == 4 || expected.last == p.graph.nodes.last.name)
      assert(!expected.dropRight(1).contains(p.graph.nodes.last.name))
      for (answer <- List(expected.mkString, expected.mkString(", "),
        expected.mkString("[" , ",", "]"), expected.mkString(" \t").toLowerCase))
        assert(q.check(answer) == Correct(), answer)
      if (expected.reverse != expected) assert(q.check(expected.reverse.mkString) != Correct())
      assert(q.check("AAAA").isInstanceOf[Incorrect])
      assert(q.check("Z").isInstanceOf[MalformedInput])
    }
  }

  test("tree search reports first-time visits with path costs, ties, and early goals") {
    import HeuristicSearchAlgorithm._
    val graph = HeuristicSearchGraph(
      List("A", "B", "C", "D", "E").map(n => HeuristicSearchNode(n, Some(0))),
      List(("A", "B", 5), ("A", "C", 1), ("C", "B", 1),
        ("B", "D", 1), ("C", "D", 2), ("D", "E", 1))
        .map { case (from, to, cost) => HeuristicSearchEdge(from, to, Some(cost)) }, "A")
    val answers = List(DepthFirst -> "BDE", BreadthFirst -> "BCDE",
      UniformCost -> "CBDE", Greedy -> "BCDE", AStar -> "CBDE")
    for ((algorithm, expected) <- answers) {
      assert(HeuristicSearch.nextExpansions(graph, algorithm).mkString == expected)
      assert(HeuristicSearch.nextExpansions(graph.copy(edges = graph.edges.reverse), algorithm).mkString == expected)
    }
  }

  test("repeated fringe entries are omitted from answers without consuming the four visits") {
    val graph = HeuristicSearchGraph(
      List("A", "B", "C", "D", "E", "F").map(n => HeuristicSearchNode(n, Some(0))),
      List(("A", "B"), ("A", "C"), ("B", "D"), ("C", "D"), ("D", "E"), ("E", "F"))
        .map { case (from, to) => HeuristicSearchEdge(from, to, Some(1)) }, "A")
    val p = HeuristicSearchProblem(graph,
      graph.nodes.zipWithIndex.map { case (n, i) => n.name -> (0.0, i.toDouble) }.toMap)
    import HeuristicSearchAlgorithm._
    for (algorithm <- List(BreadthFirst, UniformCost, Greedy, AStar)) {
      assert(HeuristicSearch.nextExpansions(graph, algorithm).mkString == "BCDE")
      assert(HeuristicSearch.nextExpansions(graph, algorithm, 20).mkString == "BCDEF")
      val q = p.questions.find(_.algorithm == algorithm).get
      assert(q.check("BCDE") == Correct())
      assert(q.check("B, C, D, E") == Correct())
      assert(q.check("BCDD") != Correct())
    }
    assert(HeuristicSearch.nextExpansions(graph, DepthFirst).mkString == "BDEF")
  }

  test("A* re-expands a cheaper path to an already recorded state with an inconsistent heuristic") {
    val graph = HeuristicSearchGraph(
      List(("A", 1), ("B", 1), ("C", 8), ("D", 1), ("E", 1), ("F", 8), ("G", 0))
        .map { case (name, h) => HeuristicSearchNode(name, Some(h)) },
      List(("A", "B", 5), ("A", "C", 1), ("A", "E", 12), ("B", "D", 1),
        ("C", "D", 1), ("D", "F", 1), ("F", "G", 10), ("E", "G", 1))
        .map { case (from, to, cost) => HeuristicSearchEdge(from, to, Some(cost)) }, "A")
    assert(graph.inconsistentEdges.nonEmpty)
    assert(graph.nodes.forall(n => graph.minimumCostsToGoal(n.name).forall(n.heuristic.get <= _)))
    // D is selected twice. Its cheaper second path brings F ahead of E.
    assert(HeuristicSearch.nextExpansions(graph, HeuristicSearchAlgorithm.AStar).mkString == "BDCF")
    assert(HeuristicSearch.nextExpansions(graph, HeuristicSearchAlgorithm.AStar, 20).mkString == "BDCFEG")
  }

  test("partial credit counts only the correct prefix and uses half-point awards") {
    def chain(names: List[String]) = HeuristicSearchProblem(
      HeuristicSearchGraph(names.map(n => HeuristicSearchNode(n, Some(0))),
        names.zip(names.tail).map { case (from, to) => HeuristicSearchEdge(from, to, Some(1)) }, "A"),
      names.zipWithIndex.map { case (name, index) => name -> (0.0, index.toDouble) }.toMap)
    val p = chain(List("A", "B", "C", "D", "E"))
    for (q <- p.questions; prefix <- 0 to 3) {
      val answer = q.expected.take(prefix) ++ List.fill(4 - prefix)("A")
      val expectedPoints = if (q.pts == 1) List(0.0, 0.0, 0.5, 0.5)(prefix) else prefix * 0.5
      for (typed <- List(answer.mkString, answer.mkString(", "))) {
        val result = q.check(typed)
        assert(q.awardedPoints(result) == expectedPoints)
        assert(result.messageHtml(q.pts).contains(
          s"starts with $prefix correct ${Scoring.plural(prefix, "node", "nodes")} out of 4"))
        if (expectedPoints > 0) {
          assert(result.isInstanceOf[PartiallyCorrect])
          assert(result.messageHtml(q.pts).contains(Scoring.points(expectedPoints) + " of"))
        } else assert(result.isInstanceOf[Incorrect])
      }
      assert(q.check("BCDE") == Correct())
      assert(q.check("BCDEA").messageHtml(q.pts).contains("starts with 4 correct nodes out of 4"))
      assert(q.awardedPoints(q.check("BCDEA")) == (if (q.pts == 1) 0.5 else 1.5))
      assert(q.check("BZDE").isInstanceOf[MalformedInput])
    }
    for (q <- chain(List("A", "B", "C")).questions) {
      assert(q.check("BC") == Correct())
      assert(q.awardedPoints(q.check("BC")) == q.pts)
      assert(q.awardedPoints(q.check("B")) == (if (q.pts == 1) 0.0 else 0.5))
      assert(q.check("BCA") != Correct())
    }
  }

  test("heuristic grading handles finite ranges, unreachable goals, and consistency violations") {
    def problem(hB: Int) = HeuristicSearchProblem(
      HeuristicSearchGraph(
        List(("A", 1), ("B", hB), ("C", 1), ("D", 4), ("E", 0))
          .map { case (name, h) => HeuristicSearchNode(name, Some(h)) },
        List(("A", "B", 2), ("A", "D", 1), ("B", "C", 1), ("C", "E", 3))
          .map { case (from, to, cost) => HeuristicSearchEdge(from, to, Some(cost)) }, "A"),
      Map("A" -> (1.0, 0.0), "B" -> (0.0, 1.0), "C" -> (0.0, 2.0),
        "D" -> (1.0, 1.0), "E" -> (1.0, 3.0)))
    val p = problem(2)
    p.optimalCost.node = "B"
    p.admissibleRange.node = "B"
    assert(p.optimalCost.check("4") == Correct())
    assert(p.optimalCost.check("3").isInstanceOf[Incorrect])
    assert(p.admissibleRange.check(" 0 - 4 ") == Correct())
    assert(p.admissibleRange.check("1-4").isInstanceOf[Incorrect])
    assert(p.admissibleRange.check("0-5").isInstanceOf[Incorrect])
    assert(p.admissibleRange.check("4").isInstanceOf[MalformedInput])
    p.optimalCost.node = "D"
    p.admissibleRange.node = "D"
    for (infinity <- List("infinity", "inf", "∞", "Infinity")) {
      assert(p.optimalCost.check(infinity) == Correct())
      assert(p.admissibleRange.check("0-" + infinity) == Correct())
    }
    assert(p.optimalCost.check("0").isInstanceOf[Incorrect])
    assert(p.admissibleRange.check("0-8").isInstanceOf[Incorrect])
    assert(p.consistency.check("YES") == Correct())
    assert(p.consistency.check("BC").isInstanceOf[Incorrect])
    val inconsistent = problem(4)
    assert(inconsistent.consistency.check("b c") == Correct())
    assert(inconsistent.consistency.check("yes").isInstanceOf[Incorrect])
    assert(inconsistent.consistency.check("CB").isInstanceOf[MalformedInput])
    for (answer <- List("no, BC", "No: B->C", "no B→C", "B -> C", "(B, C)", "⟨B,C⟩", "B,C", "no - BC", "NO. bc"))
      assert(inconsistent.consistency.check(answer) == Correct(), answer)
    assert(inconsistent.consistency.check("no, AB").isInstanceOf[Incorrect])   // a consistent edge
    assert(inconsistent.consistency.check("no").isInstanceOf[MalformedInput])  // no counterexample given
    assert(inconsistent.consistency.check("no, it is not").isInstanceOf[MalformedInput])
  }
}
