package relations

import data.Word

case class DependencyArc(head: Word, dependent: Word, label: String)

case class PredicateArgument(role: String, word: Word, dependencyLabel: String)

case class ExtractedRelation(kind: String,
                             predicate: String,
                             arguments: Seq[PredicateArgument],
                             confidence: Double,
                             evidence: Seq[String]) {

  def key(): String = {
    val args = arguments.map(arg => arg.role + "=" + arg.word.lemma).mkString(",")
    kind + ":" + predicate + "(" + args + ")"
  }
}

case class RuleContext(sentence: data.Sentence,
                       graph: data.EdgeGraph,
                       labelMap: Map[Int, String]) {

  lazy val arcs: Seq[DependencyArc] = {
    graph.destinationMap.values.toSeq.flatten
      .filter(edgeOperation => !edgeOperation.isShift())
      .flatMap(edgeOperation => {
        val edge = edgeOperation.getEdge()
        for {
          head <- word(edge.key.srcIndex)
          dependent <- word(edge.key.dstIndex)
        } yield DependencyArc(head, dependent, labelMap.getOrElse(edge.getLabel(), "none"))
      })
  }

  lazy val outgoing: Map[Int, Seq[DependencyArc]] =
    arcs.groupBy(_.head.index)

  lazy val incoming: Map[Int, DependencyArc] =
    arcs.map(arc => arc.dependent.index -> arc).toMap

  lazy val incomingByHead: Map[Int, Seq[DependencyArc]] =
    arcs.groupBy(_.dependent.index)

  def word(index: Int): Option[Word] =
    if (index >= 0 && index < sentence.words.length) Some(sentence.words(index))
    else None

  def baseLabel(label: String): String =
    label.takeWhile(_ != ':')

  def labelMatches(label: String, candidates: Set[String]): Boolean = {
    val base = baseLabel(label)
    candidates.contains(label) || candidates.contains(base)
  }

  def children(word: Word, labels: Set[String]): Seq[DependencyArc] =
    outgoing.getOrElse(word.index, Seq()).filter(arc => labelMatches(arc.label, labels))

  def child(word: Word, labels: Set[String]): Option[DependencyArc] =
    children(word, labels).headOption

  def parent(word: Word): Option[DependencyArc] =
    incoming.get(word.index)

  def dependents(word: Word): Seq[DependencyArc] =
    outgoing.getOrElse(word.index, Seq())

  def caseMarker(word: Word): Option[String] =
    child(word, Set("case", "prep")).map(_.dependent.lemma)

  def fixedChildren(word: Word): Seq[DependencyArc] =
    children(word, Set("fixed", "mwe", "flat", "compound", "compound:prt", "compound:lvc", "compound:redup", "nn"))

  def phrase(word: Word): String = {
    val lexical = fixedChildren(word).map(_.dependent).sortBy(_.index)
    (word +: lexical).sortBy(_.index).map(_.lemma).mkString(" ")
  }

  def hasFeature(word: Word, prefix: String): Boolean =
    word.features.exists(_.startsWith(prefix))
}
