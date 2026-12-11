package info.kwarc.probgen

/** the relation questions have no shared instance; each question makes its own random choices */
object RelationsProblemGenerator extends ProblemGenerator[RelationsProblem] {
  def make(): RelationsProblem = RelationsProblem()
}
