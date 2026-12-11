package info.kwarc.probgen

import org.scalatest.funsuite.AnyFunSuite
import SText._

class GeneratedByTest extends AnyFunSuite {

  test("links to a problem's page") {
    assert(Problems.query("ai1", "csp") == "?problem=csp")
    assert(Problems.query("smai", "notation") == "?course=smai&problem=notation")
    assert(Problems.link("ai1", "heuristic-search") == "https://uniformal.github.io/ProbGen/?problem=heuristic-search")
    assert(Problems.registry.map(_.slug).distinct.length == Problems.registry.length)
  }

  test("the exported problem ends with \\generatedBy") {
    val tex = SProblem(x"Intro", Nil, Problems.link("ai1", "csp")).toString
    assert(tex.contains("\\generatedBy{https://uniformal.github.io/ProbGen/?problem=csp}\n\\end{sproblem}"))
    assert(!SProblem(x"Intro", Nil).toString.contains("generatedBy"))
  }
}
