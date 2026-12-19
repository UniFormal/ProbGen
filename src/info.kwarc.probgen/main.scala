package info.kwarc.probgen

// for dom access
import org.scalajs.dom
import org.scalajs.dom.document
import org.scalajs.dom.html

// for exporting scala functions to Javascript
import scala.scalajs.js
import scala.scalajs.js.annotation.JSExportTopLevel

object main {

  private case class Slot(entry: ProblemEntry, problem: Option[Problem[?]],
                          subs: List[Problem[?]#Subproblem], fragment: SFragment) {
    def title: String = entry.title
  }

  /** the course whose problems are shown, from index.html?course=... */
  private var course: String = Problems.defaultCourse

  private var slots: Vector[Slot] = Vector.empty

  /** the index of the problem shown on the page; only one is visible at a time */
  private var current = 0

  /** the last grading result of each question, by uid */
  private val results = scala.collection.mutable.Map[String, CheckResult]()

  /** for free-text questions: the rubric criteria a student ticked, by question uid */
  private val selfChecks = scala.collection.mutable.Map[String, Set[Int]]()

  /** the sheet shown on the page; Export .tex exports this, so both always match */
  def currentSheet: Option[SDocument] =
    if (slots.isEmpty) None else Some(SDocument(slots.map(_.fragment).toList))

  /** gets called when index.html is opened, e.g. as index.html?course=smai&problem=notation */
  def main(args: Array[String]): Unit = {
    course = urlParam("course").filter(c => Problems.courses.exists(_.id == c)).getOrElse(Problems.defaultCourse)
    Option(document.querySelector("header h1")).foreach(_.textContent = s"🎓 Practice Problem Generator for ${courseInfo.heading}")
    document.title = s"ProbGen — ${courseInfo.name} Practice Problems"
    generateAndRender(urlParam("problem"))
    Hover.install()
  }

  /** the value of a parameter in the page's address, e.g. Some("smai") for "course" in index.html?course=smai */
  private def urlParam(name: String): Option[String] =
    dom.window.location.search.stripPrefix("?").split("&").iterator
      .map(_.split("=", 2))
      .collect { case Array(k, v) if k == name => js.URIUtils.decodeURIComponent(v) }
      .nextOption()

  /** puts the shown problem into the page's address, so that it can be bookmarked or linked to */
  private def updateUrl(): Unit = {
    try dom.window.history.replaceState(null, "", Problems.query(course, slots(current).entry.slug))
    catch { case _: Throwable => } // some browsers refuse this for pages opened from a file
  }

  /** @param start the slug of the problem to show first; the first problem if unknown */
  def generateAndRender(start: Option[String] = None): Unit = {
    val entries = Problems.forCourse(course)
    slots = Vector.empty
    current = start.map(s => entries.indexWhere(_.slug == s)).filter(_ >= 0).getOrElse(0)
    results.clear()
    selfChecks.clear()
    val container = document.getElementById("container").asInstanceOf[html.Element]
    container.innerHTML = "<p class='loading'>Generating problems…</p>"

    // use requestAnimationFrame and setTimeout so it actually renders "Generating problems..."
    dom.window.requestAnimationFrame { _ =>
      dom.window.setTimeout(() => {
        try {
          slots = entries.map(buildSlot).toVector
          container.innerHTML = slots.zipWithIndex.map { case (s, i) => renderCard(s, i) }.mkString
          renderSidebar()
          TeXExport.refreshIfOpen()
        } catch {
          case e: Throwable =>
            container.innerHTML = s"<pre style='color:red;padding:20px'>ERROR: ${e.getMessage}\n${e.getClass.getName}</pre>"
            e.printStackTrace()
        }
      }, 0)
    }
  }

  /** generates one problem and chooses its questions; errors stay inside the card */
  private def buildSlot(entry: ProblemEntry): Slot =
    try {
      val p = entry.make()
      val subs = p.chooseSubproblems()
      val sp = p.toSTeX(subs).copy(generatedBy = Problems.link(course, entry.slug))
      Slot(entry, Some(p), subs, SFragment(entry.title, List(sp)))
    } catch {
      case e: Throwable =>
        e.printStackTrace()
        val msg = SText(s"<pre class='gen-error'>${Html.esc(e.toString)}</pre>")
        Slot(entry, None, Nil, SFragment(entry.title, List(SProblem(msg, Nil))))
    }

  private def renderCard(s: Slot, i: Int): String = {
    val active = if (i == current) " active" else ""
    /** a button to the neighbouring problem, disabled at either end of the sheet */
    def neighbour(j: Int, cls: String, label: String => String) =
      if (slots.isDefinedAt(j))
        s"""<button class="$cls" onclick="showProblem($j)">${label(Html.esc(slots(j).title))}</button>"""
      else s"""<button class="$cls" disabled>${label("")}</button>"""
    s"""<section class="problem-card$active" id="card-$i">
         <div class="card-head">
           <div>
             <div class="card-kicker">Problem ${i + 1} of ${slots.length}</div>
             <h2>${Html.esc(s.title)}</h2>
           </div>
           <div class="card-score" id="score-$i">${scoreText(s)}</div>
         </div>
         <div class="content">${s.fragment.toHTML}</div>
         <nav class="card-nav">
           ${neighbour(i - 1, "nav-prev", t => s"<span class='nav-dir'>&larr; Previous</span><span class='nav-title'>$t</span>")}
           <button class="nav-new" onclick="regenerateProblem($i)" title="Replace this problem by a new random one">&#8635; New version of this problem</button>
           ${neighbour(i + 1, "nav-next", t => s"<span class='nav-dir'>Next &rarr;</span><span class='nav-title'>$t</span>")}
         </nav>
       </section>"""
  }

  /** shows problem i and hides the others */
  @JSExportTopLevel("showProblem")
  def showProblem(i: Int): Unit = {
    if (!slots.isDefinedAt(i)) return
    current = i
    slots.indices.foreach { j =>
      val card = document.getElementById(s"card-$j")
      if (card != null) card.classList.toggle("active", j == i)
    }
    renderSidebar()
    updateUrl()
    dom.window.scrollTo(0, 0)
  }

  @JSExportTopLevel("regenerateProblem")
  def regenerateProblem(i: Int): Unit = {
    if (!slots.isDefinedAt(i)) return
    slots(i).subs.foreach { s => results.remove(s.uid); selfChecks.remove(s.uid) }
    slots = slots.updated(i, buildSlot(slots(i).entry))
    replaceElement(s"card-$i", renderCard(slots(i), i))
    renderScores()
    TeXExport.refreshIfOpen()
  }

  private def findQuestion(uid: String): Option[Problem[?]#Subproblem] =
    slots.iterator.flatMap(_.subs.find(_.uid == uid)).nextOption()

  private def replaceElement(id: String, html: String): Unit = {
    val el = document.getElementById(id)
    if (el != null) el.outerHTML = html
  }

  // Sidebar

  private def earned(s: Slot): Double =
    s.subs.flatMap(sub => results.get(sub.uid).map(r => sub.awardedPoints(r))).sum

  private def total(s: Slot): Int = s.subs.map(_.pts).sum

  private def scoreText(s: Slot): String = s"${Scoring.points(earned(s))} / ${total(s)} pts"

  /** the scores changed: redraw the sidebar and the score in each card's header */
  private def renderScores(): Unit = {
    renderSidebar()
    slots.zipWithIndex.foreach { case (s, i) =>
      val el = document.getElementById(s"score-$i")
      if (el != null) el.innerHTML = scoreText(s)
    }
  }

  private def courseInfo: Course = Problems.courses.find(_.id == course).getOrElse(Problems.courses.head)

  /** draws the sidebar from `slots`, `results` and `current`; called after every change */
  private def renderSidebar(): Unit = {
    val sidebar = document.getElementById("sidebar").asInstanceOf[html.Element]
    if (sidebar == null) return
    val problems = slots.zipWithIndex.map { case (s, i) =>
      val active = if (i == current) " active" else ""
      s"""<li class="sb-problem$active">
           <button onclick="showProblem($i)">
             <span class="sb-num">${i + 1}</span>
             <span class="sb-title">${Html.esc(s.title)}</span>
             <span class="sb-score">${Scoring.points(earned(s))}/${total(s)}</span>
           </button>
         </li>"""
    }.mkString
    val got = slots.map(earned).sum
    val max = slots.map(total).sum
    val pct = if (max == 0) 0 else Math.round(100 * got / max)
    sidebar.innerHTML =
      s"""<div class="sb-total">
            <div class="sb-total-label">${Html.esc(courseInfo.name)} &middot; Your score</div>
            <div class="sb-total-value"><b>${Scoring.points(got)}</b> / $max pts</div>
            <div class="sb-bar"><div style="width:$pct%"></div></div>
          </div>
          <ol class="sb-problems">$problems</ol>"""
  }

  /** called from within the javascript embedeed in the HTML generated from a Problem
    * (exported to Javascript so that the Javascript can find it)
    */
  @JSExportTopLevel("checkAnswer")
  def checkAnswer(id: String): Unit = {
    val inputEl = document.getElementById(s"ans-$id").asInstanceOf[html.Element]
    val fbEl    = document.getElementById(s"fb-$id").asInstanceOf[html.Element]

    findQuestion(id) match {
      case None =>
        showFeedback(fbEl, "error", "Problem not found — try reloading the page.")
      case Some(sub) =>
        // (see answers.scala) the result knows how to present itself, so adding a new kind of result never requires a change here [This is submoptimal, but it works for now]
        // check boxes are read as T/F in order, like a typed answer
        val boxes = document.querySelectorAll(s"#sub-$id input.choice-input")
        val answer =
          if (boxes.length > 0) (0 until boxes.length).map(i => if (boxes(i).asInstanceOf[html.Input].checked) "T" else "F").mkString(",")
          else if (inputEl == null) ""
          else if (inputEl.tagName == "TEXTAREA") inputEl.asInstanceOf[html.TextArea].value
          else inputEl.asInstanceOf[html.Input].value
        val res = sub.check(answer)
        if (inputEl != null) inputEl.style.borderColor = res.borderColor
        showFeedback(fbEl, res.cssClass, res.messageHtml(sub.pts))
        // an unreadable answer is not an attempt
        if (!res.isInstanceOf[MalformedInput]) results(id) = res
        selfChecks.remove(id)
        renderScores()
    }

    // show animation so it is clear that the input was checked again
    showFlash(fbEl)
  }

  @JSExportTopLevel("selfGrade")
  def selfGrade(uid: String, criterion: Int, ticked: Boolean): Unit =
    findQuestion(uid) match {
      case Some(sub) if sub.rubric.isDefined =>
        val classes = sub.rubric.get.classes
        val now = selfChecks.getOrElse(uid, Set.empty)
        val checks = if (ticked) now + criterion else now - criterion
        selfChecks(uid) = checks
        val result = SelfGraded(checks.toList.map(i => classes(i).points).sum, sub.pts)
        results(uid) = result
        val total = document.getElementById(s"sg-$uid")
        if (total != null) total.innerHTML = result.messageHtml(sub.pts)
        renderScores()
      case _ =>
    }

  def showFlash(el: html.Element): Unit = {
    val flashClass = "flash"
    el.classList.remove(flashClass)
    dom.window.setTimeout(() => el.classList.add(flashClass), 0)
    dom.window.setTimeout(() => el.classList.remove(flashClass), 250)
  }

  def showFeedback(el: html.Element, cls: String, msg: String): Unit = {
    el.className     = s"feedback $cls"
    el.innerHTML     = msg
    el.style.display = "block"
  }
}
