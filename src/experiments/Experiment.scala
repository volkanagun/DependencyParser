package experiments

import data.{DependencyParse, EdgeGraph}
import models.{FrequencyModel, GraphAttentionModel, SparseForwardModel}


object Experiment {

  def model(params: Params): FrequencyModel = {
    if (params.isFrequency()) new FrequencyModel(params)
    else if(params.isLineer()) new SparseForwardModel(params)
    else if(params.isAttention()) new GraphAttentionModel(params)
    /*/* else if(params.isAttention()) new GraphAttentionModel()
     else if(params.isConvolution()) new GraphConvolutionModel()*/
     else new GraphEmbeddingModel(params.nwalks)*/
    else null
  }

  def trainSupervised(params: Params): FrequencyModel = {
    val sentences = new Dataset()
      .readTreebanks(params.treebankFile())
    val nn = model(params)

    nn.build(sentences)
    nn.init()
    nn.train(sentences)
    nn.compile()
    nn.saveModel()
  }

  def trainSemisupervised(params: Params): FrequencyModel = {
    val nn = trainSupervised(params)
    val sentences = new Dataset().readDependency(nn, params.sentencesFilename(), params.maxSentences)

    //feed graph with unsupervised
    nn.expand(sentences)
    nn.saveModel()
    nn
  }
  def trainIncremental(params: Params): FrequencyModel = {
    var model = trainSupervised(params)
    var p = params
    for(i<-0 until params.nnIncrementalEpocs){
      model = trainSemisupervised(p)
      p = trainUpdate(p)
    }
    model
  }

  def trainUpdate(params:Params):Params={
    val maxTokenLength = params.maxTokenLength + math.round(params.maxTokenLength * 0.2f)
    val topEdges = math.max(params.topEdges - math.round(params.topEdges * 0.2f), 1)
    val topParses = math.max(params.topParses - math.round(params.topParses * 0.2f), 1)
    val topResults = math.max(params.topResults - math.round(params.topParses * 0.2f), 1)
    val nnThreshold = math.min(params.nnThreshold + math.round(params.nnThreshold * 0.2f), 0.95)

    val cparams = params.copy()
    cparams.maxTokenLength = maxTokenLength
    cparams.topEdges = topEdges
    cparams.topParses = topParses
    cparams.topResults = topResults
    cparams.nnThreshold = nnThreshold
    cparams

  }

  def test(model: FrequencyModel, params: Params): Array[(EdgeGraph, EdgeGraph, Double)] = {

    val sentences = new Dataset()
      .readTreebanks(params.testTreebankFile())


    val labelMap = model.toLabelMap()
    val wordMap = model.toWordMap()

    sentences.filter(sentence => sentence.size() < params.maxTokenLength).toList.map(sentence => {
        println("Parsing sentence: " + sentence.text)
        val originalGraph = model.toGraph(sentence)
        val time = System.currentTimeMillis()
        val predictedGraph = new DependencyParse(model, sentence, params.maxDepth, params.topEdges, params.topParses)
          .parseBeam()
        val passed = System.currentTimeMillis() - time
        (originalGraph, predictedGraph, passed.toDouble)
      }).toArray
      .filter(tuple => tuple._2.isDefined)
      .map(tuple => (tuple._1, tuple._2.get, tuple._3))
  }

  def test(model: FrequencyModel, params: Params, top: Int): Array[(EdgeGraph, Array[EdgeGraph], Double)] = {

    val sentences = new Dataset()
      .readTreebanks(params.testTreebankFile())

    val labelMap = model.toLabelMap()
    val wordMap = model.toWordMap()

    sentences.filter(sentence => sentence.size() < params.maxTokenLength).toList.map(sentence => {
        println("Parsing sentence: " + sentence.text)
        val originalGraph = model.toGraph(sentence)
        val time = System.currentTimeMillis()
        val predictedGraph = new DependencyParse(model, sentence, params.maxDepth, params.topEdges, params.topParses).parseBeamTopGraph(top)
        val passed = System.currentTimeMillis() - time

        (originalGraph, predictedGraph, passed.toDouble)
      }).toArray
      .map(tuple => (tuple._1, tuple._2, tuple._3))
  }

  def testLAS(model: FrequencyModel, evaluationLAS: Evaluation, sentences: Array[(EdgeGraph, EdgeGraph, Double)]): Evaluation = {

    val labelMap = model.toLabelMap()
    val wordMap = model.toWordMap()

    sentences.foreach { case (originalGraph, predictedGraph, time) => {
      evaluationLAS.evaluateLAS(time, originalGraph, predictedGraph)
    }}

    evaluationLAS
  }

  def testUAS(model: FrequencyModel, evaluationUAS: Evaluation, sentences: Array[(EdgeGraph, EdgeGraph, Double)]): Evaluation = {

    sentences.foreach { case (originalGraph, predictedGraph, time) => {
      evaluationUAS.evaluateUAS(time, originalGraph, predictedGraph)
    }}

    evaluationUAS
  }

  def testTop(model: FrequencyModel, evaluationTop: Evaluation, sentences: Array[(EdgeGraph, Array[EdgeGraph], Double)]): Evaluation = {

    sentences.foreach { case (originalGraph, predictedGraphs, time) => {
      evaluationTop.evaluateTop(originalGraph, predictedGraphs)
    }}

    evaluationTop
  }


  def evaluate(params: Params): Unit = {
    //train
    val model = if (params.isSemisupervised()) trainSemisupervised(params)
    else if(params.isIncremental()) trainIncremental(params)
    else  trainSupervised(params)
    //test
    val labelMap = model.toLabelMap()
    val wordMap = model.toWordMap()

    val testGraphs = test(model, params)
    val evaluationLAS = new Evaluation(labelMap, params, "LAS")
    val evaluationUAS = new Evaluation(wordMap, params, "UAS")
    val evaluationTOP = new Evaluation(labelMap, params, "TOP")

    testLAS(model, evaluationLAS, testGraphs)
    testUAS(model, evaluationUAS, testGraphs)
    val testTopGraphs = test(model, params, params.topResults)
    testTop(model, evaluationTOP, testTopGraphs)

    evaluationLAS.summary().save()
    evaluationUAS.summary().save()
    evaluationTOP.summary().save()
  }

  def experiments(): Array[Params] = {
    val p = new Params()

    val seq = p.models.flatMap(model => {
      p.sentenceSizes.flatMap(sentenceSize => {
        p.approaches.map(approach => {
          val pp = new Params()
          pp.model = model
          pp.approach = approach
          pp.maxSentences = sentenceSize
          pp.language = "turkish"
          pp
        })
      })
    })

    seq
  }

  def main(args: Array[String]): Unit = {
    experiments().foreach(p => evaluate(p))
  }
}
