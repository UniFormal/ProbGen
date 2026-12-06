package info.kwarc.probgen

import org.scalatest.funsuite.AnyFunSuite
import SText._

class DefinedWordTest extends AnyFunSuite {

  test("a defined word in TeX and HTML") {
    val w = Words.admissible
    assert(w.toString == "\\sr{admissible?admissible}{admissible}")
    assert(w.uri == "http://mathhub.info?a=smglom/search&p=mod&m=admissible&s=admissible")
    assert(w.toHTML.contains("data-uri=\"http://mathhub.info?a=smglom/search&amp;p=mod&amp;m=admissible&amp;s=admissible\""))
    assert(w.toHTML.endsWith(">admissible</span>"))
    assert(Words.expanded.toString == "\\sr{tree-search?expand}{expanded}")
    assert(Words.minimax.uri.startsWith("http://mathhub.info?a=courses/FAU/AI/course&p=game-play/slides&m=minimax-algo&"))
  }

  test("plurals and capitals") {
    assert(Words.heuristic.s.text == "heuristics")
    assert(Words.policy.s.text == "policies")
    assert(Words.constraint.cap.s.toString == "\\sr{csp?constraint}{Constraints}")
  }

  test("a problem uses the modules of its words, each once, before the text") {
    val p = SProblem(x"Is the ${Words.heuristic} ${Words.admissible} and ${Words.consistent}?",
      List(SSubproblem(1, x"Is every ${Words.heuristic} ${Words.admissible}?", SSolution(1, Nil))))
    val tex = p.toString
    assert(tex.split("\\\\usemodule\\[smglom/search\\]\\{mod\\?admissible\\}", -1).length == 2)
    assert(tex.contains("\\usemodule[smglom/search]{mod?heuristic}"))
    assert(tex.indexOf("\\usemodule") < tex.indexOf("Is the"))
  }

  test("generated problems link their words") {
    for (e <- Problems.registry; _ <- 1 to 5) {
      val p = e.make()
      val sp = p.toSTeX(p.chooseSubproblems())
      val words = DefinedWord.in(sp)
      if (e.slug != "notation") assert(words.nonEmpty, e.slug)
      val tex = sp.toString
      words.foreach { w =>
        assert(tex.contains(w.toString), w)
        assert(tex.contains(w.usemodule), w)
      }
    }
  }
}
