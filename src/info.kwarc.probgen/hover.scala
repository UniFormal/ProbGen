package info.kwarc.probgen

import org.scalajs.dom
import org.scalajs.dom.document
import scala.concurrent.{Future, Promise}
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js
import scala.scalajs.js.Thenable.Implicits.*

/** shows the definition of a defined word (see [[DefinedWord]]) in a popup, fetched from MathHub
  *
  * Words in a definition are defined words again, so popups can be nested; they form a stack.
  */
object Hover {
  private val fragmentApi = "https://mathhub.info/content/fragment?uri="
  private val definitionsApi = "https://mathhub.info/content/los?problems=false&uri="
  private val timeoutMs = 8000
  private val openDelay = 250
  private val closeDelay = 400

  private sealed trait Definition
  private case class Found(css: List[String], body: String) extends Definition
  private case object Missing extends Definition
  private case object Failed extends Definition

  private val cache = scala.collection.mutable.Map[String, Future[Definition]]()

  private def definition(uri: String): Future[Definition] = cache.getOrElseUpdate(uri, {
    val result = Promise[Definition]()
    dom.window.setTimeout(() => result.trySuccess(Failed), timeoutMs)
    english(uri).recover { case _ => uri }
      .flatMap(get(fragmentApi, _))
      .map(_.map(parse).getOrElse(Missing))
      .recover { case _ => Failed }
      .foreach(result.trySuccess)
    result.future.foreach(d => if (d == Failed) cache.remove(uri)) // try again on the next hover
    result.future
  })

  /** the text of a 200 response, None for 404 */
  private def get(api: String, uri: String): Future[Option[String]] =
    dom.fetch(api + js.URIUtils.encodeURIComponent(uri)).toFuture.flatMap(r => r.text().toFuture.map { t =>
      if (r.status == 200) Some(t) else if (r.status == 404) None else throw new Exception(s"status ${r.status}")
    })

  /** MathHub lists the definitions of a symbol in all languages, as [[uri, {type: "Definition"}], ...],
    * and without this would return any of them; we take an English one, preferably from the symbol's archive
    */
  private def english(symbol: String): Future[String] = get(definitionsApi, symbol).map {
    case Some(json) =>
      val definitions = js.JSON.parse(json).asInstanceOf[js.Array[js.Array[js.Dynamic]]].toList
        .collect { case lo if (lo(1).selectDynamic("type"): Any) == "Definition" => lo(0).asInstanceOf[String] }
      val en = definitions.filter(d => (d + "&").contains("&l=en&"))
      val archive = "?a=" + symbol.drop(symbol.indexOf("?a=") + 3).takeWhile(_ != '&') + "&"
      en.find(_.contains(archive)).orElse(en.headOption).getOrElse(symbol)
    case None => symbol
  }

  /** the API returns [uri, [{Link: css}, ...], html] */
  private def parse(json: String): Definition = try {
    val a = js.JSON.parse(json).asInstanceOf[js.Array[js.Dynamic]]
    val css = a(1).asInstanceOf[js.Array[js.Dynamic]].toList.map(_.Link: Any).collect { case s: String => s }
    Found(css, a(2).asInstanceOf[String])
  } catch { case _: Throwable => Failed }

  // ── Popups ──────────────────────────────────────────────────────────────

  private case class Popup(word: dom.Element, host: dom.html.Div)
  private var stack = Vector.empty[Popup]
  private var openTimer: Option[Int] = None
  private var closeTimer: Option[Int] = None

  def install(): Unit = {
    document.addEventListener("mouseover", (e: dom.MouseEvent) =>
      popupOf(e.target) match {
        case Some(i) => hoverAt(i, None)
        case None => hoverAt(-1, closest(e.target, ".dw[data-uri]"))
      })
    document.addEventListener("click", (e: dom.MouseEvent) =>
      if (popupOf(e.target).isEmpty) closest(e.target, ".dw[data-uri]") match {
        case Some(w) => e.preventDefault(); show(0, w) // e.g. does not tick the check box whose label the word is in
        case None => close(0)
      })
    document.addEventListener("focusin", (e: dom.FocusEvent) =>
      if (popupOf(e.target).isEmpty) closest(e.target, ".dw[data-uri]") match {
        case Some(w) => show(0, w)
        case None => close(0)
      })
    document.addEventListener("keydown", (e: dom.KeyboardEvent) => if (e.key == "Escape") close(0))
  }

  private def closest(t: dom.EventTarget, selector: String): Option[dom.Element] = t match {
    case e: dom.Element => Option(e.closest(selector))
    case _ => None
  }

  private def popupOf(t: dom.EventTarget): Option[Int] = t match {
    case n: dom.Node => Some(stack.indexWhere(_.host.contains(n))).filter(_ >= 0)
    case _ => None
  }

  private def cancel(t: Option[Int]): Unit = t.foreach(dom.window.clearTimeout)

  /** the pointer is over popup `level` (-1: the page), possibly over a word in it */
  private def hoverAt(level: Int, word: Option[dom.Element]): Unit = {
    cancel(openTimer); cancel(closeTimer)
    val keep = word match {
      case Some(w) if stack.lift(level + 1).exists(_.word == w) => level + 1
      case Some(w) => openTimer = Some(dom.window.setTimeout(() => show(level + 1, w), openDelay)); level
      case None => level
    }
    if (stack.length > keep + 1) closeTimer = Some(dom.window.setTimeout(() => close(keep + 1), closeDelay))
  }

  /** removes the popups from `level` upwards */
  private def close(level: Int): Unit = {
    stack.drop(level).foreach(_.host.remove())
    stack = stack.take(level)
  }

  private def show(level: Int, word: dom.Element): Unit = {
    cancel(openTimer)
    if (stack.lift(level).exists(_.word == word)) return
    close(level)
    val uri = Option(word.getAttribute("data-uri")).getOrElse(word.getAttribute("data-ftml-head"))
    val host = document.createElement("div").asInstanceOf[dom.html.Div]
    host.className = "dw-popup"
    // a shadow root, so that MathHub's styles do not change the page and vice versa
    val root = host.asInstanceOf[js.Dynamic].attachShadow(js.Dynamic.literal(mode = "open")).asInstanceOf[dom.ShadowRoot]
    val style = document.createElement("style")
    style.textContent = popupStyle
    val body = document.createElement("div").asInstanceOf[dom.html.Div]
    body.className = "dw-body"
    body.innerHTML = "<p class='dw-note'>Loading the definition&hellip;</p>"
    root.appendChild(style)
    root.appendChild(body)
    root.addEventListener("mouseover", (e: dom.MouseEvent) => {
      e.stopPropagation()
      hoverAt(stack.indexWhere(_.host == host), closest(e.target, "[data-ftml-head]"))
    })
    root.addEventListener("click", (e: dom.MouseEvent) =>
      closest(e.target, "[data-ftml-head]").foreach(w => show(stack.indexWhere(_.host == host) + 1, w)))
    document.body.appendChild(host)
    stack :+= Popup(word, host)
    place(host, word)
    // late styles and fonts change the size; keep the popup inside the window
    if (js.typeOf(js.Dynamic.global.ResizeObserver) != "undefined")
      new dom.ResizeObserver((_, _) => place(host, word)).observe(host)
    definition(uri).foreach { d =>
      if (stack.exists(_.host == host)) fill(root, body, d, uri).foreach(_ => place(host, word))
    }
  }

  private def fill(root: dom.ShadowRoot, body: dom.Element, d: Definition, uri: String): Future[Unit] = {
    val link = s"""<a class="dw-link" href="${Html.esc(uri.replaceFirst("^http:", "https:").replace(" ", "%20"))}" target="_blank" rel="noopener">Open on MathHub</a>"""
    d match {
      case Found(css, content) =>
        // fonts do not load from inside a shadow root, the other styles must stay inside it
        val (fontCss, otherCss) = css.partition(_.contains("/fonts/"))
        fontCss.filter(fonts.add).foreach(href => document.head.appendChild(styleSheet(href)))
        val sheets = otherCss.map(styleSheet)
        sheets.foreach(root.appendChild)
        // without its styles, the definition is laid out one word per line, so wait for them
        loaded(sheets).map { _ =>
          body.innerHTML = ""
          body.appendChild(sanitized(content))
          body.insertAdjacentHTML("beforeend", s"<p class='dw-foot'>$link</p>")
        }
      case Missing =>
        body.innerHTML = s"<p class='dw-note'>There is no definition on MathHub yet.</p><p class='dw-foot'>$link</p>"
        Future.unit
      case Failed =>
        body.innerHTML = s"<p class='dw-note'>The definition could not be loaded.</p><p class='dw-foot'>$link</p>"
        Future.unit
    }
  }

  /** completes when the style sheets have loaded or failed, after at most 3 seconds */
  private def loaded(sheets: List[dom.Element]): Future[Unit] = {
    val done = Promise[Unit]()
    var waiting = sheets.length
    if (waiting == 0) done.trySuccess(())
    sheets.foreach { l =>
      val one: js.Function1[dom.Event, Unit] = _ => { waiting -= 1; if (waiting == 0) done.trySuccess(()) }
      l.addEventListener("load", one)
      l.addEventListener("error", one)
    }
    dom.window.setTimeout(() => done.trySuccess(()), 3000)
    done.future
  }

  private val fonts = scala.collection.mutable.Set[String]()

  private def styleSheet(href: String): dom.Element = {
    val l = document.createElement("link")
    l.setAttribute("rel", "stylesheet")
    l.setAttribute("href", href)
    l
  }

  /** MathHub's HTML without anything that could run code in our page */
  private def sanitized(content: String): dom.DocumentFragment = {
    val t = document.createElement("template").asInstanceOf[dom.HTMLTemplateElement]
    t.innerHTML = content
    t.content.querySelectorAll("script, iframe, object, embed, link, meta, base, form").foreach(_.remove())
    t.content.querySelectorAll("*").foreach { el =>
      val names = el.asInstanceOf[js.Dynamic].getAttributeNames().asInstanceOf[js.Array[String]].toList
      names.filter(_.toLowerCase.startsWith("on")).foreach(el.removeAttribute)
      Option(el.getAttribute("href")).filter(_.trim.toLowerCase.startsWith("javascript:")).foreach(_ => el.removeAttribute("href"))
    }
    t.content
  }

  /** puts the popup under the word, inside the window */
  private def place(host: dom.html.Div, word: dom.Element): Unit = {
    // nested words have display:contents and no box of their own, so measure their text
    val r = try {
      val range = document.createRange()
      range.selectNodeContents(word)
      range.getBoundingClientRect()
    } catch { case _: Throwable => word.getBoundingClientRect() }
    val w = dom.window
    val left = math.max(8.0, math.min(r.left, w.innerWidth - host.offsetWidth - 8))
    host.style.left = s"${left + w.scrollX}px"
    host.style.top = s"${r.bottom + w.scrollY + 6}px"
  }

  private val popupStyle =
    """.dw-body { font-size: 14px; line-height: 1.45; }
      |.dw-note { margin: 0; opacity: .75; font-style: italic; }
      |.dw-foot { margin: 8px 0 0; font-size: 12px; }
      |.dw-link { color: #2f6fb8; }
      |[data-ftml-head] { color: dodgerblue; cursor: help; }
      |[data-ftml-definiendum] { color: mediumvioletred; }
      |""".stripMargin
}
