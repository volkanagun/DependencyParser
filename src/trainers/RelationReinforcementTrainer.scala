package trainers

import data.{DependencyParse, EdgeGraph, Sentence}
import experiments.Params
import models.FrequencyModel
import relations.{ExtractedRelation, EmbeddingsDB, RelationExtractor, RuleContext, RuleHypothesis, RuleInducer}

case class RelationState(sentence: Sentence, candidateGraphs: Seq[EdgeGraph], relations: Seq[ExtractedRelation])

case class RelationAction(graph: EdgeGraph, relations: Seq[ExtractedRelation])

case class RelationReward(parseScore: Double, relationScore: Double) {
  def total: Double = parseScore + relationScore
}

class RelationReinforcementTrainer(model: FrequencyModel,
                                   params: Params,
                                   extractor: RelationExtractor = new RelationExtractor(),
                                   embeddings: EmbeddingsDB = new EmbeddingsDB(),
                                   inducer: RuleInducer = new RuleInducer()) {

  def episode(sentence: Sentence): Option[(RelationAction, RelationReward)] = {
    val candidates = new DependencyParse(model, sentence, params.maxDepth, params.topEdges, params.topParses)
      .parseBeamTopGraph(params.topResults)
      .toSeq

    if (candidates.isEmpty) None
    else {
      val labelMap = model.toLabelMap()
      val actions = candidates.map(graph => {
        val relations = extractor.extract(sentence, graph, labelMap)
        RelationAction(graph, relations)
      })

      val best = actions.maxBy(action => reward(action).total)
      embeddings.train(best.relations)
      Some(best -> reward(best))
    }
  }

  def train(sentences: Seq[Sentence], epochs: Int): Seq[RuleHypothesis] = {
    var examples = Seq[(RuleContext, Seq[ExtractedRelation])]()

    for (_ <- 0 until epochs; sentence <- sentences) {
      episode(sentence).foreach { case (action, _) =>
        val context = RuleContext(sentence, action.graph, model.toLabelMap())
        examples = examples :+ (context -> action.relations)
      }
    }

    inducer.induce(examples)
  }

  private def reward(action: RelationAction): RelationReward = {
    val parseScore = action.graph.getUASScore() + action.graph.getLASScore()
    val relationScore = action.relations.map(relation => relation.confidence + embeddings.score(relation.kind + ":" + relation.predicate, relation.arguments)).sum
    RelationReward(parseScore, relationScore)
  }
}
