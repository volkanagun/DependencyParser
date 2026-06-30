package relations

import data.{EdgeGraph, Sentence}

class RelationExtractor(val rules: Seq[RelationRule] = RelationExtractor.defaultRules) {

  def extract(sentence: Sentence, graph: EdgeGraph, labelMap: Map[Int, String]): Seq[ExtractedRelation] = {
    val context = RuleContext(sentence, graph, labelMap)
    rules.flatMap(rule => rule.extract(context))
      .groupBy(_.key())
      .values
      .map(relations => relations.maxBy(_.confidence))
      .toSeq
      .sortBy(_.key())
  }
}

object RelationExtractor {
  val defaultRules: Seq[RelationRule] = Seq(
    new PredicateArgumentRule(),
    new CopularIsARule(),
    new AppositiveIsARule(),
    new NameRule(),
    new PartOfRule(),
    new HasARule(),
    new AttributeRule(),
    new ModifierRule(),
    new LexicalCompoundRule(),
    new CoordinationRule(),
    new TemporalRule(),
    new SpatialRule(),
    new MannerRule(),
    new PurposeRule(),
    new CauseRule(),
    new ComparisonRule(),
    new QuantifierRule(),
    new ClausalRelationRule(),
    new AgentRule()
  )
}
