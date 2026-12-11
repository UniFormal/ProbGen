package info.kwarc.probgen

import org.scalajs.dom
import org.scalajs.dom.document
import org.scalajs.dom.html
import scala.scalajs.js
import scala.scalajs.js.annotation.JSExportTopLevel

/** one problem generator of the page
  *
  * @param slug    stable name used in links, e.g. index.html?problem=heuristic-search
  * @param courses the courses whose page shows it, e.g. index.html?course=smai
  * @param make    a factory, so that each problem can be regenerated on its own
  */
case class ProblemEntry(slug: String, title: String, courses: List[String], make: () => Problem[?])

/** @param heading shown in the page header: "Practice Problem Generator for <heading>" */
case class Course(id: String, name: String, heading: String)

object Problems {
  val registry: List[ProblemEntry] = List(
    ProblemEntry("notation", "Mathematical Notation", List("ai1", "smai"), () => NotationProblemGenerator.make()),
    ProblemEntry("relations", "Relations and Functions", List("smai"), () => RelationsProblemGenerator.make()),
    ProblemEntry("search", "Search Problems", List("ai1"), () => SearchProblemGenerator.make()),
    ProblemEntry("adversarial-search", "Adversarial Search", List("ai1"), () => MinimaxProblemGenerator.make()),
    ProblemEntry("heuristic-search", "Heuristic Search", List("ai1"), () => HeuristicSearchProblemGenerator.make()),
    ProblemEntry("propositional-logic", "Propositional Logic", List("ai1"), () => LogicProblemGenerator.make()),
    // ProblemEntry("first-order-logic", "First-Order Logic", List("ai1"), () => FOLProblemGenerator.make()),
    ProblemEntry("csp", "Constraint Satisfaction", List("ai1"), () => CSPGenerator.make()),
    ProblemEntry("abstract-probability", "Abstract Probability", List("ai1"), () => AbstractProbabilityProblemGenerator.make()),
    // ProblemEntry("concrete-probability", "Concrete Probability", List("ai1"), () => ConcreteProbabilityProblemGenerator.make()),
    ProblemEntry("mdp", "MDP", List("ai1"), () => MDPGenerator.make())
  )

  /** the courses with their own page; the first is the default */
  val courses: List[Course] = List(Course("ai1", "AI 1", "AI 1+2"), Course("smai", "SMAI", "SMAI"))

  def defaultCourse: String = courses.head.id

  def forCourse(course: String): List[ProblemEntry] = registry.filter(_.courses.contains(course))

  val site = "https://uniformal.github.io/ProbGen/"

  /** e.g. ?course=smai&problem=notation; the default course is left out */
  def query(course: String, slug: String): String =
    ((if (course == defaultCourse) Nil else List(s"course=$course")) :+ s"problem=$slug").mkString("?", "&", "")

  /** the public page of a problem, put into its exported LaTeX as \generatedBy */
  def link(course: String, slug: String): String = site + query(course, slug)
}

object TeXExport {

  /** the sheet currently shown on the page, ready to hand to pdflatex */
  def sheet(): String =
    main.currentSheet.map(_.toStringFull).getOrElse("% no problems have been generated yet")

  /** the sTeX source as a string; callable from the browser console */
  @JSExportTopLevel("problemTeX")
  def problemTeX(): String = sheet()

  /** shows the sTeX in the page and offers it as a problem.tex download */
  @JSExportTopLevel("exportTeX")
  def exportTeX(): Unit = {
    val panel = document.getElementById("output-panel").asInstanceOf[html.Element]
    if (panel == null) return
    renderPanel(panel)
    panel.style.display = "block"
    panel.scrollIntoView()
  }

  /** re-renders an open panel, which would otherwise show the old sheet */
  def refreshIfOpen(): Unit = {
    val panel = document.getElementById("output-panel").asInstanceOf[html.Element]
    if (panel != null && panel.style.display == "block") renderPanel(panel)
  }

  private def renderPanel(panel: html.Element): Unit = {
    val tex = try sheet()
              catch { case e: Throwable => "% generation failed: " + e.getMessage }

    panel.innerHTML =
      s"""<div class="panel-section">
         |  <h3>Generated sTeX</h3>
         |  <div class="panel-box">
         |    <div class="panel-title">problem.tex
         |      <span class="panel-note">&mdash; save it next to stexlight.sty, then run
         |      <code>pdflatex problem.tex</code></span></div>
         |    <div class="panel-row">
         |      <button id="tex-dl" onclick="downloadTeX()">&#11015; Download problem.tex</button>
         |      <button class="panel-close" onclick="document.getElementById('output-panel').style.display='none'">Close</button>
         |    </div>
         |    <textarea id="tex-out" readonly rows="24"
         |      style="width:100%;margin-top:10px;font-family:'Courier New',monospace;
         |             font-size:12px;padding:10px;border:1.5px solid #ccd3de;border-radius:7px;"
         |      >${Html.esc(tex)}</textarea>
         |  </div>
         |</div>""".stripMargin
  }

  /** saves the currently shown sTeX as problem.tex */
  @JSExportTopLevel("downloadTeX")
  def downloadTeX(): Unit = {
    val area = document.getElementById("tex-out").asInstanceOf[html.TextArea]
    val tex  = if (area != null) area.value else sheet()
    val blob = new dom.Blob(js.Array[dom.BlobPart](tex))
    val url  = dom.URL.createObjectURL(blob)
    val a    = document.createElement("a").asInstanceOf[html.Anchor]
    a.href = url
    a.setAttribute("download", "problem.tex")
    a.style.display = "none"
    document.body.appendChild(a)
    a.click()
    document.body.removeChild(a)
    dom.URL.revokeObjectURL(url)
  }
}
