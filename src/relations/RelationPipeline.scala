package relations

import data.{DependencyParse, EdgeGraph, Sentence}
import experiments.Params
import models.FrequencyModel

class RelationPipeline(model: FrequencyModel,
                       params: Params,
                       extractor: RelationExtractor = new RelationExtractor()) {

  def parse(sentence: Sentence): Option[EdgeGraph] =
    new DependencyParse(model, sentence, params.maxDepth, params.topEdges, params.topParses).parseBeam()

  def parseAndExtract(sentence: Sentence): Seq[ExtractedRelation] =
    parse(sentence).map(graph => extractor.extract(sentence, graph, model.toLabelMap())).getOrElse(Seq())

  def extract(sentence: Sentence, graph: EdgeGraph): Seq[ExtractedRelation] =
    extractor.extract(sentence, graph, model.toLabelMap())
}

