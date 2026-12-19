package info.kwarc.probgen

/** a word in a problem text that refers to the sTeX symbol defining it
  *
  * @param module as in \usemodule, e.g. "mod?admissible" for source/mod/admissible.en.tex
  * @param plural if not just text + "s"
  */
case class DefinedWord(text: String, archive: String, module: String, symbol: String, plural: String = "") extends SText {
  private def path = module.takeWhile(_ != '?')
  private def name = module.drop(path.length + 1)
  def uri = s"http://mathhub.info?a=$archive&p=$path&m=$name&s=$symbol"
  // Structure members have their own URI, but their enclosing module supplies the TeX import.
  def usemodule = s"\\usemodule[$archive]{$path?${name.takeWhile(_ != '/')}}"

  def s: DefinedWord = copy(text = if (plural.nonEmpty) plural else text + "s")
  def cap: DefinedWord = copy(text = text.capitalize, plural = plural.capitalize)

  // qualified by the module so that equally named symbols (e.g. two kinds of "consistent") do not clash
  override def toString = s"\\sr{$name?$symbol}{$text}"
  def toHTML = s"""<span class="dw" data-uri="${Html.esc(uri)}" tabindex="0">${Html.esc(text)}</span>"""
}

object DefinedWord {
  def in(s: STeXSyntax): List[DefinedWord] = s match {
    case w: DefinedWord => List(w)
    case e: SEnvironment => e.body.toList.flatMap(in)
    case t: SSnippet => t.body.toList.flatMap(in)
    case SItem(b) => in(b)
    case SChoice(t, _) => in(t)
    case _ => Nil
  }
}

/** the defined words used in problem texts; symbols as in the local MathHub (smglom and the AI-1 notes) */
object Words {
  private def w(archive: String, module: String, symbol: String, text: String = "", plural: String = "") =
    DefinedWord(if (text.nonEmpty) text else symbol, archive, module, symbol, plural)
  private val course = "courses/FAU/AI/course"

  val fullyObservable = w("smglom/ai-agents", "mod?envtypes", "fully observable")
  val deterministic = w("smglom/ai-agents", "mod?envtypes", "deterministic")
  val stochastic = w("smglom/ai-agents", "mod?envtypes", "stochastic")
  val applicable = w("smglom/theocs", "mod?transition", "applicable")

  val searchProblem = w("smglom/search", "mod?search-problem", "search problem")
  val searchSolution = w("smglom/search", "mod?search-problem", "solution")
  val searchAlgorithm = w("smglom/search", "mod?search-algorithm", "search algorithm")
  val fringe = w("smglom/search", "mod?tree-search", "fringe")
  val expanded = w("smglom/search", "mod?tree-search", "expand", "expanded")
  val heuristic = w("smglom/search", "mod?heuristic", "heuristic")
  val admissible = w("smglom/search", "mod?admissible", "admissible")
  val consistent = w("smglom/search", "mod?consistent", "consistent")

  val minimax = w(course, "game-play/slides?minimax-algo", "minimax")
  val evaluationFunction = w(course, "game-play/slides?evaluation-function", "evaluation function")

  val constraintNetwork = w("smglom/csp", "mod?constraint-network", "constraint network")
  val constraint = w("smglom/csp", "mod?csp", "constraint")
  val cspSolution = w("smglom/csp", "mod?csnet-solution", "solution")
  val arcConsistent = w("smglom/csp", "mod?arc-consistent", "acv", "arc-consistent")
  val forwardChecking = w(course, "csp/slides?forward-checking", "forward checking")

  val assignment = w("smglom/logic", "mod?variable-assignment", "variable assignment", "assignment")
  val satisfying = w("smglom/logic", "mod?semprops", "satisfying")
  val falsifying = w("smglom/logic", "mod?semprops", "falsifying")
  val valid = w("smglom/logic", "mod?smprops", "valid")
  val equivalent = w("smglom/logic", "mod?equivalent", "equivalent")
  val cnf = w("smglom/logic", "mod?normal-forms", "CNF", "Conjunctive Normal Form")
  val dnf = w("smglom/logic", "mod?normal-forms", "DNF", "Disjunctive Normal Form")

  val firstOrderLogicWithEquality = w("smglom/logic", "mod?pl1eq", "FOLEQ", "first-order logic with equality")
  val folSignature = w("smglom/logic", "mod?first-order-signature", "first-order signature", "signature")
  val functionConstant = w("smglom/logic", "mod?first-order-signature/first-order signature", "function constant")
  val predicateConstant = w("smglom/logic", "mod?first-order-signature/first-order signature", "predicate constant")
  val arity = w("smglom/sets", "mod?arity", "arity", plural = "arities")
  val closed = w("smglom/grammar", "mod?free-bound", "closed")
  val wellFormed = w("smglom/grammar", "mod?wfexp", "well-formed")
  val folModel = w("smglom/logic", "mod?pl1-model", "first-order model", "model")
  val universe = w("smglom/logic", "mod?pl1-model/first-order model", "universe")
  val interpretation = w("smglom/logic", "mod?pl1-model/first-order model", "interpretation")

  val mdp = w("smglom/probability", "mod?MDP", "MDP")
  val reward = w("smglom/probability", "mod?MDP", "reward")
  val discountFactor = w(course, "rational-decisions/slides?MDP-statelist", "discount factor")
  val policy = w("smglom/search", "mod?policy", "policy", plural = "policies")
  val valueIteration = w(course, "rational-decisions/slides?value-iteration-algo", "value iteration")
  val policyIteration = w(course, "rational-decisions/slides?policy-iteration-algo", "policy iteration")
  val policyEvaluation = w(course, "rational-decisions/slides?policy-iteration", "policy evaluation")
  val pomdp = w("smglom/probability", "mod?POMDP", "POMDP")
  val beliefState = w(course, "rational-agents/slides?world-models", "belief state")

  val relation = w("smglom/sets", "mod?relation", "relation")
  val reflexive = w("smglom/sets", "mod?reflexive", "reflexive")
  val irreflexive = w("smglom/sets", "mod?reflexive", "irreflexive")
  val symmetric = w("smglom/sets", "mod?symmetric", "symmetric")
  val antisymmetric = w("smglom/sets", "mod?symmetric", "antisymmetric")
  val transitive = w("smglom/sets", "mod?transitive", "transitive")
  val equivalenceRelation = w("smglom/sets", "mod?equivalence-relation", "equivalence relation")
  val partialOrder = w("smglom/sets", "mod?partial-order", "partial ordering", "partial order")
  val equivalenceClass = w("smglom/sets", "mod?quotientset", "equivalence class", plural = "equivalence classes")
  val quotientSet = w("smglom/sets", "mod?quotientset", "quotient set")
  val composition = w("smglom/sets", "mod?relation-composition", "composition")
  val converse = w("smglom/sets", "mod?converse-relation", "converse relation")
  val function = w("smglom/sets", "mod?functions", "total function", "function")
  val injective = w("smglom/sets", "mod?injective", "injective")
  val surjective = w("smglom/sets", "mod?surjective", "surjective")
  val bijective = w("smglom/sets", "mod?bijective", "bijective")

  val randomVariable = w("smglom/probability", "mod?random-variable", "random variable")
  val jointDistribution = w(course, "probabilistic-reasoning/slides?probdist", "full joint probability distribution", "joint probability distribution")
}
