package models
import data._
import experiments.Params

class FrequencyModel(params:Params) extends Serializable {
  //Frequency based scoring

  var featureDictionary = Map[String, Int]("root"->0)
  var wordDictionary = Map[String, Int]("root"->0)
  var lemmaDictionary = Map[String, Int]("root"->0)
  var posDictionary = Map[String, Int]("root"->0)
  var labelDictionary = Map[String, Int]("none" -> 0)

  var wordPair = Map[Key, Array[Score]]()
  var wordLemmaPair = Map[Key, Array[Score]]()
  var wordPOSPair = Map[Key, Array[Score]]()
  var wordFeaturePair = Map[Key, Array[Score]]()

  var lemmaPair = Map[Key, Array[Score]]()
  var lemmaWordPair = Map[Key, Array[Score]]()
  var lemmaPOSPair = Map[Key, Array[Score]]()
  var lemmaFeaturePair = Map[Key, Array[Score]]()

  var posPair = Map[Key, Array[Score]]()
  var posWordPair = Map[Key, Array[Score]]()
  var posLemmaPair = Map[Key, Array[Score]]()
  var posFeaturePair = Map[Key, Array[Score]]()

  var featurePair = Map[Key, Array[Score]]()
  var featureWordPair = Map[Key, Array[Score]]()
  var featureLemmaPair = Map[Key, Array[Score]]()
  var featurePOSPair = Map[Key, Array[Score]]()

  def toLabelMap(): Map[Int, String] = {
    labelDictionary.map(pair => pair.swap)
  }

  def toWordMap(): Map[Int, String] = {
    wordDictionary.map(pair => pair.swap)
  }

  def toGraph(sentence: Sentence): EdgeGraph = {
    val vertices = sentence.words.map(word => new Vertex(retrieveWord(word.lemma), word.index, retrieveFeature(word.features), 0d)).toSet

    val sourceMap = sentence.map.toArray.flatMap { case (_, links) => links.map(wordLink =>
        (new Vertex(retrieveWord(wordLink.source.lemma), wordLink.source.index), {
          val srcID = retrieveWord(wordLink.source.lemma)
          val dstID = retrieveWord(wordLink.destination.lemma)
          val edge = new Edge(srcID, dstID, retrieveLabel(wordLink.label))
          new EdgeOperation(edge, "test")
        }))
      }.groupBy(pair => pair._1).view.mapValues(array => array.map(pair => pair._2))
      .toMap

    val destinationMap = sentence.map.toArray.flatMap { case (_, links) => links.map(wordLink =>
        (new Vertex(retrieveWord(wordLink.destination.lemma), wordLink.destination.index), {
          val srcID = retrieveWord(wordLink.source.lemma)
          val dstID = retrieveWord(wordLink.destination.lemma)
          val edge = new Edge(srcID, dstID, retrieveLabel(wordLink.label))
          new EdgeOperation(edge, "test")
        }))
      }.groupBy(pair => pair._1).view.mapValues(array => array.map(pair => pair._2))
      .toMap

    new EdgeGraph(vertices, sourceMap, destinationMap)
  }

  def score(edgeTree:EdgeTree, top:Int):Option[Edge] ={
    val edges = suggest(edgeTree, top)
    val score = edges.map(edge=> edge.getScore()).sum
    Some(new Edge(edgeTree.getKey(), new Score(0, 1, score)))
  }


  def suggest(edgeTree: EdgeTree, topEdges:Int): Array[Edge] = {
    if (edgeTree.isShift()) Array(edgeTree.getEdge())
    else {
      suggestEdges(edgeTree, topEdges)
    }
  }


  def suggestEdges(edgeTree:EdgeTree, topEdges:Int): Array[Edge] = {

    var scoreMap = Map[Int, Score]()
    val wordKey = edgeTree.getKey()
    scoreMap = suggest(wordPair, scoreMap, wordKey.wordPair(), 1.0)
    scoreMap = suggest(lemmaPair, scoreMap, wordKey.lemmaPair(), 1.0)
    scoreMap = suggest(wordLemmaPair, scoreMap, wordKey.wordLemmaPair(), 1.0)
    scoreMap = suggest(wordPOSPair, scoreMap, wordKey.wordPOSPair(), 1.0)
    scoreMap = suggest(lemmaWordPair, scoreMap, wordKey.lemmaWordPair(), 1.0)
    scoreMap = suggest(lemmaPOSPair, scoreMap, wordKey.lemmaPOSPair(), 1.0)
    scoreMap = suggest(posWordPair, scoreMap, wordKey.posWordPair(), 1.0)
    scoreMap = suggest(posLemmaPair, scoreMap, wordKey.posLemmaPair(), 1.0)


/*    scoreMap = suggestLookup(posPair, scoreMap, wordKey.posPair(), 1.0)
    scoreMap = suggestLookup(featurePair, scoreMap, wordKey.featurePairs(), 0.75)
    scoreMap = suggestLookup(wordFeaturePair, scoreMap, wordKey.wordFeaturePair(), 1.25)*/
    scoreMap.map{case(_, score)=> new Edge(wordKey, score)}.toArray.sortBy(edge=> edge.getScore())
      .reverse
      .take(topEdges)
  }


  def suggest(pairs:Map[Key, Array[Score]], weightMap:Map[Int, Score], key:Key, weight:Double):Map[Int, Score]={
    suggest(pairs, weightMap, Array(key), weight)
  }
  def suggestLookup(pairs:Map[Key, Array[Score]], weightMap:Map[Int, Score], key:Key, weight:Double):Map[Int, Score]={
    suggestLookup(pairs, weightMap, Array(key), weight)
  }

  def suggest(pairs:Map[Key, Array[Score]], weightMap:Map[Int, Score], keys:Array[Key], weight:Double):Map[Int, Score]={
    var scoreMap = weightMap
    keys.flatMap(key=> pairs.getOrElse(key, Array[Score]())).foreach(score=>{
      scoreMap = scoreMap.updated(score.label, scoreMap.getOrElse(score.label, new Score(score.label))
        .addWeight(score.weight, weight))
    })
    scoreMap
  }
  def suggestLookup(pairs:Map[Key, Array[Score]], weightMap:Map[Int, Score], keys:Array[Key], weight:Double):Map[Int, Score]={
    keys.flatMap(key=> pairs.getOrElse(key, Array[Score]())).foreach(score=>{
      weightMap.getOrElse(score.label, new Score(score.label))
        .addWeight(score.weight, weight)
    })
    weightMap
  }

  def build(array: Array[Sentence]): this.type = {

    array.foreach(sentence => {
      sentence.map.foreach { case (srcWord, links) => {
        updateWord(srcWord.word)
        updateLemma(srcWord.lemma)
        updatePOS(srcWord.pos)
        updateFeature(srcWord.features)
        links.foreach(wordLink => {
          val dstWord = wordLink.destination
          updateWord(dstWord.word)
          updateLemma(dstWord.lemma)
          updatePOS(dstWord.pos)
          updateFeature(dstWord.features)
          updateLabel(wordLink.label)
        })
      }
      }
    })
    this
  }

  def init():this.type  = this
  def inputSize():Int = 0

  def saveModel():this.type  = {

    this
  }

  def expand(array:Array[Sentence]):this.type ={
    train(array)
  }

  def train(array: Array[Sentence]): this.type = {

    array.foreach(sentence => {
      sentence.map.foreach { case (_, links) => {

        links.foreach(wordLink => {

          val srcWord = wordLink.source
          val srcId = retrieveWord(srcWord.word)
          val srcIndex = srcWord.index
          val srcLemmaId = retrieveWord(srcWord.lemma)
          val srcPOSId = retrievePOS(srcWord.lemma)
          val srcFeaturesId = retrieveFeature(srcWord.features)
          val dstWord = wordLink.destination
          val dstId = retrieveWord(dstWord.word)
          val dstIndex = dstWord.index
          val dstLemmaId = retrieveLemma(dstWord.lemma)
          val dstPOSId = retrievePOS(dstWord.pos)
          val dstFeaturesId = retrieveFeature(dstWord.features)
          val label = retrieveLabel(wordLink.label)

          val key = new Key(srcId, dstId)
            .setSrcLemma(srcLemmaId)
            .setSrcIndex(srcIndex)
            .setSrcPOS(srcPOSId)
            .setSrcFeatures(srcFeaturesId)
            .setDstLemma(dstLemmaId)
            .setDstIndex(dstIndex)
            .setDstPOS(dstPOSId)
            .setDstFeatures(dstFeaturesId)

          val edgeWord = new Edge(key, new Score(label))
          count(edgeWord)
        })
      }
      }
    })

    this
  }

  def unsupervised(array: Array[Array[(EdgeGraph, Edge)]]): this.type = {
    array.foreach(path => {
      path.foreach { case (graph, edge) => count(edge) }
    })

    this
  }

  def compile(): this.type = {
    wordPair.foreach { case (_, array) => {
      val total = array.map(score => score.count).sum
      array.foreach(score => score.normalize(total))
    }
    }
    featurePair.foreach { case (_, array) => {
      val total = array.map(score => score.count).sum
      array.foreach(score => score.normalize(total))
    }
    }
    this
  }

  def count(edge:Edge):this.type ={

    val wordCount = edge.key
    val wordLemmaCount = edge.key.wordLemmaPair()
    val wordPOSCount = edge.key.wordPOSPair()
    val wordFeatureCounts = edge.key.wordFeaturePair()

    wordPair = count(wordPair, wordCount, edge.score)
    wordLemmaPair = count(wordLemmaPair, wordLemmaCount, edge.score)
    wordPOSPair = count(wordPOSPair, wordPOSCount, edge.score)
    wordFeatureCounts.foreach(key=> {
      wordFeaturePair = count(wordFeaturePair, key, edge.score)
    })

    val lemmaCount = edge.key.lemmaPair()
    val lemmaWordCount = edge.key.lemmaWordPair()
    val lemmaPOSCount = edge.key.lemmaPOSPair()
    val lemmaFeatureCounts = edge.key.lemmaFeaturePair()

    lemmaPair = count(lemmaPair, lemmaCount, edge.score)
    lemmaWordPair = count(lemmaWordPair, lemmaWordCount, edge.score)
    lemmaPOSPair = count(lemmaPOSPair, lemmaPOSCount, edge.score)
    lemmaFeatureCounts.foreach(key=> {
      lemmaFeaturePair = count(lemmaFeaturePair, key, edge.score)
    })

    val posCount = edge.key.posPair()
    val posWordCount = edge.key.posWordPair()
    val posLemmaCount = edge.key.posLemmaPair()
    val posFeatureCounts = edge.key.posFeaturePair()

    posPair = count(posPair, posCount, edge.score)
    posWordPair = count(posWordPair, posWordCount, edge.score)
    posLemmaPair = count(posLemmaPair, posLemmaCount, edge.score)
    posFeatureCounts.foreach(key=> {
      posFeaturePair = count(posFeaturePair, key, edge.score)
    })

    val featureCounts = edge.key.featurePairs()
    val featurePOSCounts = edge.key.featurePOSPair()
    val featureLemmaCounts = edge.key.featureLemmaPair()
    val featureWordCounts = edge.key.featureWordPair()

    featureCounts.foreach(key=> {
      featurePair = count(featurePair, key, edge.score)
    })
    featurePOSCounts.foreach(key=> {
      featurePOSPair = count(featurePOSPair, key, edge.score)
    })
    featureLemmaCounts.foreach(key=> {
      featureLemmaPair = count(featureLemmaPair, key, edge.score)
    })

    featureWordCounts.foreach(key=> {
      featureWordPair = count(featureWordPair, key, edge.score)
    })

    this

  }

  def count(map:Map[Key, Array[Score]], key:Key, score: Score): Map[Key, Array[Score]] = {
    if (map.contains(key)) {
      val index = map(key).indexOf(score)
      if (index == -1) {
        map.updated(key, map(key) :+ score)
      }
      else {
        map(key)(index).incBy(1)
        map
      }

    } else {
      map.updated(key, Array(score))
    }

  }


  def itemScore(edge: Edge): Double = {
    wordPair.getOrElse(edge.key, Array[Score]())
      .filter(score => score.label == edge.score.label)
      .map(score => score.weight).sum
  }


  def itemScore(src: Array[Int], dst: Array[Int], label: Int): Double = {
    src.flatMap(s => dst.map(d => new Edge(s, d, label))).map(itemScore(_))
      .sum
  }

  def featureScore(edge: Edge): Double = {
    featurePair.getOrElse(edge.key, Array[Score]())
      .filter(score => score.label == edge.score.label)
      .map(score => score.weight).sum
  }

  def featureScore(edges: Array[Edge]): Double = {
    edges.map(edge => featureScore(edge)).sum
  }


  def featureScore(src: Array[Int], dst: Array[Int], label: Int): Double = {
    src.flatMap(s => dst.map(d => new Edge(s, d, label))).map(featureScore(_))
      .sum
  }

  def retrieveWord(item: String): Int = {
    wordDictionary.getOrElse(item, 0)
  }
  def retrieveLemma(item: String): Int = {
    lemmaDictionary.getOrElse(item, 0)
  }
  def retrievePOS(item: String): Int = {
    posDictionary.getOrElse(item, 0)
  }

  def updateWord(item: String): Int = {
    val index = wordDictionary.getOrElse(item, wordDictionary.size)
    wordDictionary = wordDictionary.updated(item, index)
    index
  }

  def updateLemma(item: String): Int = {
    val index = lemmaDictionary.getOrElse(item, lemmaDictionary.size)
    lemmaDictionary = lemmaDictionary.updated(item, index)
    index
  }
  def updatePOS(item: String): Int = {
    val index = posDictionary.getOrElse(item, posDictionary.size)
    posDictionary = posDictionary.updated(item, index)
    index
  }

  def updateFeature(item: String): Int = {
    val index = featureDictionary.getOrElse(item, featureDictionary.size)
    featureDictionary = featureDictionary.updated(item, index)
    index
  }

  def updateFeature(item: Array[String]): Array[Int] = {
    item.map(ii => updateFeature(ii))
  }


  def updateLabel(item: String): Int = {
    val index = labelDictionary.getOrElse(item, labelDictionary.size)
    labelDictionary = labelDictionary.updated(item, index)
    index
  }

  def retrieve(items: Array[String]): Array[Int] = {
    items.map(word => wordDictionary.getOrElse(word, 0))
  }

  def retrieveFeature(items: Array[String]): Array[Int] = {
    items.map(word => featureDictionary.getOrElse(word, 0))
  }

  def retrieveLabel(item: String): Int = {
    labelDictionary.getOrElse(item, 0)
  }

  def retrieveLabel(items: Array[String]): Array[Int] = {
    items.map(word => labelDictionary.getOrElse(word, 0))
  }
}

