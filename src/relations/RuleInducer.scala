package relations

case class RuleHypothesis(name: String,
                          relationKind: String,
                          headPos: String,
                          dependencyLabel: String,
                          dependentPos: String,
                          support: Int,
                          confidence: Double,
                          lift: Double,
                          cluster: String)

class RuleInducer(minSupport: Int = 5, minConfidence: Double = 0.55, minLift: Double = 1.25) {

  def induce(examples: Seq[(RuleContext, Seq[ExtractedRelation])]): Seq[RuleHypothesis] = {
    val signatures = examples.flatMap { case (context, relations) =>
      val relationByArgument = relations
        .flatMap(relation => relation.arguments.map(arg => (arg.word.index, arg.word.lemma) -> relation.kind))
        .groupBy(_._1)
        .view
        .mapValues(_.map(_._2).distinct)
        .toMap

      context.arcs.flatMap(arc => {
        val kinds = relationByArgument.getOrElse((arc.dependent.index, arc.dependent.lemma), Seq("predicate"))
        kinds.map(kind => (kind, signature(arc)))
      })
    }

    hypotheses(signatures)
  }

  def induce(contexts: Seq[RuleContext], seedRelations: Seq[ExtractedRelation]): Seq[RuleHypothesis] = {
    val relationByArgument = seedRelations
      .flatMap(relation => relation.arguments.map(arg => (relation.kind, arg.word.index)))
      .groupBy(identity)
      .view
      .mapValues(_.size)
      .toMap

    val signatures = contexts.flatMap(context => {
      context.arcs.map(arc => {
        val relationKinds = relationByArgument.keys
          .filter { case (_, index) => index == arc.dependent.index }
          .map(_._1)
          .toSeq

        val kinds = if (relationKinds.nonEmpty) relationKinds else Seq("predicate")
        kinds.map(kind => (kind, signature(arc)))
      }).flatten
    })

    hypotheses(signatures)
  }

  private def hypotheses(signatures: Seq[(String, String)]): Seq[RuleHypothesis] = {
    val signatureCounts = signatures.groupBy(identity).view.mapValues(_.size).toMap
    val relationCounts = signatures.groupBy(_._1).view.mapValues(_.size).toMap
    val patternCounts = signatures.groupBy(_._2).view.mapValues(_.size).toMap
    val total = math.max(signatures.size, 1).toDouble

    signatureCounts.toSeq.flatMap { case ((kind, sig), count) =>
      val confidence = count.toDouble / math.max(patternCounts(sig), 1)
      val expected = relationCounts.getOrElse(kind, 0).toDouble / total
      val lift = if (expected == 0d) 0d else confidence / expected

      if (count >= minSupport && confidence >= minConfidence && lift >= minLift) {
        val Array(headPos, label, dependentPos) = sig.split("\\|", -1)
        Some(RuleHypothesis(
          name = "induced_" + kind + "_" + label.replace(':', '_'),
          relationKind = kind,
          headPos = headPos,
          dependencyLabel = label,
          dependentPos = dependentPos,
          support = count,
          confidence = confidence,
          lift = lift,
          cluster = headPos + "->" + dependentPos
        ))
      }
      else None
    }.sortBy(hypothesis => (-hypothesis.lift, -hypothesis.support, hypothesis.name))
  }

  private def signature(arc: DependencyArc): String =
    arc.head.pos + "|" + arc.label + "|" + arc.dependent.pos
}
