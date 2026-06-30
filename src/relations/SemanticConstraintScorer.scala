package relations

import data.EdgeTree

class SemanticConstraintScorer(embeddings: EmbeddingsDB, weight: Double = 0.2) {

  def score(edgeTree: EdgeTree, labelMap: Map[Int, String]): Double = {
    val operation = edgeTree.getOperation()
    if (operation == null || operation.isShift() || operation.src2target.length < 2) 0d
    else {
      val predicate = operation.src2target.head
      val argument = operation.src2target.last
      val edgeLabel = labelMap.getOrElse(edgeTree.getEdge().getLabel(), operation.relType)
      val role = dependencyRole(edgeLabel)
      val predicateKey = "predicate:" + predicate.lemma
      val loss = embeddings.transRLoss(predicateKey, argument.lemma, role)
      val compatibility = embeddings.predicateCompatibility(predicateKey, argument.lemma, role)
      weight * (compatibility - loss)
    }
  }

  private def dependencyRole(label: String): String = {
    if (label.startsWith("nsubj") || label.startsWith("csubj")) "subject"
    else if (label == "obj" || label == "iobj") "object"
    else if (label.startsWith("obl")) "oblique"
    else if (label == "xcomp" || label == "ccomp") "complement"
    else label
  }
}
