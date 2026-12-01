package info.kwarc.probgen

enum HeuristicSearchAlgorithm(val title: String, val points: Int) {
  case DepthFirst extends HeuristicSearchAlgorithm("Depth-first search", 1)
  case BreadthFirst extends HeuristicSearchAlgorithm("Breadth-first search", 1)
  case UniformCost extends HeuristicSearchAlgorithm("Uniform-cost search", 2)
  case Greedy extends HeuristicSearchAlgorithm("Greedy search", 2)
  case AStar extends HeuristicSearchAlgorithm("A*-search", 2)
}

object HeuristicSearch {
  /** This is the lecture's treesearch algorithm: nodes are expanded multiple times
    * when reached through different paths.
    * Record at most count first-time visits after the root.
    * Repeated states are still expanded, but appear only once in the answer.
    */
  def nextExpansions(
      problem: HeuristicSearchGraph,
      strategy: HeuristicSearchAlgorithm,
      count: Int = 4
  ): List[String] = {
    case class Node(name: String, depth: Int, cost: Int)
    val heuristics = problem.nodes.map(n => n.name -> n.heuristic).toMap
    val goal = problem.nodes.map(_.name).max
    val successors = problem.edges.groupBy(_.from)
    var fringe = List(Node(problem.root, 0, 0))
    var recorded = Set(problem.root)
    val result = List.newBuilder[String]
    var selected = 0

    def priority(node: Node): Int = strategy match {
      case HeuristicSearchAlgorithm.BreadthFirst => node.depth
      case HeuristicSearchAlgorithm.UniformCost => node.cost
      case HeuristicSearchAlgorithm.Greedy => heuristics(node.name).get
      case HeuristicSearchAlgorithm.AStar => node.cost + heuristics(node.name).get
      case HeuristicSearchAlgorithm.DepthFirst => 0
    }

    def expand(node: Node): List[Node] =
      successors.getOrElse(node.name, Nil).sortBy(_.to).map { edge =>
        val cost = strategy match {
          case HeuristicSearchAlgorithm.UniformCost | HeuristicSearchAlgorithm.AStar =>
            node.cost + edge.cost.get
          case _ => 0
        }
        Node(edge.to, node.depth + 1, cost)
      }

    while (fringe.nonEmpty && selected < count) {
      if (strategy != HeuristicSearchAlgorithm.DepthFirst)
        fringe = fringe.sortBy(node => (priority(node), node.name))
      val node = fringe.head
      fringe = fringe.tail
      if (!recorded(node.name)) {
        recorded += node.name
        result += node.name
        selected += 1
      }
      // GoalTest precedes expand, as in the lecture. Include the goal in the trace.
      if (node.name == goal) return result.result()
      fringe = expand(node) ::: fringe
    }
    result.result()
  }
}
