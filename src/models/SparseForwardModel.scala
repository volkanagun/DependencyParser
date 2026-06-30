package models

import data.{DependencyParse, Edge, EdgeGraph, EdgeOperation, EdgeTree, Operation, Score, Sentence}
import experiments.Params
import nn.NNFeedForward
import org.bytedeco.pytorch.{InputArchive, OutputArchive}
import relations.SemanticConstraintScorer
import torch.optim.Adam
import torch.{Float32, Tensor}

import java.io.File
import scala.collection.parallel.CollectionConverters.ArrayIsParallelizable


class SparseForwardModel(params: Params) extends FrequencyModel(params) {

  var operationMap = Map("LEFT" -> 0, "RIGHT" -> 1, "SHIFT" -> 2, "root" -> 3)
  var modelname = "lineer-model"
  var semanticConstraint: Option[SemanticConstraintScorer] = None
  lazy val model: NNFeedForward = loadModel()

  def setSemanticConstraint(scorer: SemanticConstraintScorer): this.type = {
    semanticConstraint = Some(scorer)
    this
  }

  override def score(edgeTree: EdgeTree, topEdges: Int): Option[Edge] = {
    val singleTree = Array(edgeTree)
    val array:Seq[Seq[Float]] = featureLast(singleTree).head
    val inputArr = torch.Tensor[Float](array).asInstanceOf[Tensor[Float32]]
    val valid = torch.noGrad {
      model(inputArr).squeeze().item match {
        case value: Number => value.floatValue()
        case value => value.toString.toFloat
      }
    }

    val constrainedScore = valid + semanticConstraint.map(_.score(edgeTree, toLabelMap())).getOrElse(0d)

    if (constrainedScore > params.nnThreshold) Some(new Edge(edgeTree.getKey(), new Score(0, 1, constrainedScore)))
    else None
  }

  def createModel(): NNFeedForward = {
    new NNFeedForward(inputSize(), params.nnHiddenSize)
  }

  def saveModel(module: torch.nn.Module): torch.nn.Module = {
    val fname = params.binaryFilename(modelname)
    val saveFileForInference = new File(fname)
    Option(saveFileForInference.getParentFile).foreach(_.mkdirs())

    val archive = new OutputArchive()
    module.save(archive)
    archive.save_to(fname)
    module
  }

  override def saveModel(): this.type = {
    saveModel(model)
    this
  }

  def loadModel(): NNFeedForward  = {
    val module = createModel()
    if (params.binaryExists(modelname) && params.nnLoad) {
      val fname = params.binaryFilename(modelname)
      println("Loading from " + fname)

      val archive = new InputArchive()
      archive.load_from(fname)
      module.load(archive)
    }
    module
  }


  def optimize(trainingDataset: => Iterator[(Tensor[Float32], Tensor[Float32])]): NNFeedForward = {
    val optimizer = new Adam(model.parameters, params.nnLearningRate)

    for (_ <- 0 until params.nnEpocs) {
      trainingDataset.foreach { case (input, label) =>
        optimizer.zeroGrad()
        val loss = model.loss(input, label)
        loss.backward()
        optimizer.step()
      }
    }

    model
  }


  def featureSize(): Int = 2

  def labelSize(): Int = 1

  def iterator(samples: Seq[(Seq[Seq[Seq[Float]]], Seq[Float])]): Iterator[(Tensor[Float32], Tensor[Float32])] = {
    samples.iterator.grouped(math.max(1, params.nnBatchSize)).map { batch =>
      val inputBatch = batch.map { case (input, _) => input.head }
      val outputBatch = batch.map { case (_, output) => output }
      val inputTensor = torch.Tensor[Float](inputBatch).asInstanceOf[Tensor[Float32]]
      val outputTensor = torch.Tensor[Float](outputBatch).asInstanceOf[Tensor[Float32]]
      (inputTensor, outputTensor)
    }
  }

  def tryBlock[R](block: => R): Option[R] = {
    try {
      val r = block
      Some(r)
    } catch {
      case _: Exception => {
        println("Error in graph construction")
        None
      }
    }
  }

  override def train(array: Array[Sentence]): this.type = {

    val samples = array.par.filter(sentence => sentence.words.length < params.maxTokenLength)
      .flatMap(sentence => tryBlock(supervised(sentence)))
      .flatMap(sentences => sentences)
      .toArray

    if(samples.nonEmpty) {
      optimize(iterator(samples))
    }

    this
  }

  override def expand(array: Array[Sentence]): this.type = {


    val samples = array.par.filter(sentence => sentence.words.length < params.maxTokenLength)
      .flatMap(sentence => tryBlock(supervised(sentence)))
      .flatMap(sentences => sentences)
      .toArray.toSeq

    if(samples.nonEmpty) {
      optimize(iterator(samples))
    }

    this
  }


  def supervised(sentence: Sentence): Seq[(Seq[Seq[Seq[Float]]], Seq[Float])] = {

    println("Parsing supervised sentence: " + sentence.text)

    val originalGraph = toGraph(sentence)
    val predictedParses = new DependencyParse(this, sentence, 3, 5, 10).parseBeamPairs(params.topResults)
    val inputOutput = predictedParses.flatMap { case (sequence, graph) => {
      val output = if (supervisedLabel(originalGraph, graph)) Seq(1f) else Seq(0f)
      sequence.sliding(params.nnWindowSize, 1).map(sequence => {
        val bowInput = featureLast(sequence)
        (bowInput, output)
      }).filter { case (bowInput, _) => !bowInput.isEmpty }
    }
    }.toSeq

    inputOutput
  }

  def unsupervised(sentence: Sentence): Seq[(Seq[Seq[Seq[Float]]], Seq[Float])] = {

    println("Parsing unsupervised sentence: " + sentence.text)

    val predictedParses = new DependencyParse(this, sentence, 3, 5, 10).parseBeamPairs(params.topResults)
    val precisionParse = predictedParses.head._2
    val inputOutput = predictedParses.flatMap { case (sequence, graph) => {
      val output = if (supervisedLabel(precisionParse, graph)) Seq(1f) else Seq(0f)
      sequence.sliding(params.nnWindowSize, 1).map(sequence => {
        val bowInput = featureLast(sequence)
        (bowInput, output)
      })
    }
    }

    inputOutput
  }

  def supervisedLabel(originalGraph: EdgeGraph, predictedGraph: EdgeGraph): Boolean = {

    val originalLAS = originalGraph.toLAS()
    val predictedLAS = predictedGraph.toLAS()
    var t = true

    originalLAS.foreach { case ((osrc, odst), olabel) => {
      val plabel = predictedLAS.getOrElse((osrc, odst), 0)

      if (olabel != plabel) {
        t = false
      }
    }
    }
    t
  }

  def featureTensor(inputs: Seq[Seq[Seq[Float]]]): Seq[Tensor[Float32]] = {
    inputs.head.map(value => torch.Tensor[Float](value))
  }

  def featureLast(edgeTrees: Array[EdgeTree]): Seq[Seq[Seq[Float]]] = {
    val last = edgeTrees.last
    val lemma = vector(lemmaDictionary.size, last.getEdge().key.srcLemma, last.getEdge().key.dstLemma)
    val pos = vector(posDictionary.size, last.getEdge().key.srcPOS, last.getEdge().key.dstPOS)
    val features = vector(featureDictionary.size, last.getEdge().key.srcFeatures, last.getEdge().key.dstFeatures)
    val ops = vector(operationMap, last.getOperation().opType)
    val array = Seq(lemma ++ pos ++ features ++ ops)
    Seq(array)
  }

  def featureSequence(edgeTree: Array[EdgeTree]): Seq[Seq[Float]] = {
    val crrSize = bowTreeSize()
    var array = Seq.fill[Seq[Float]](edgeTree.length)(Seq.fill[Float](crrSize)(0f))
    for (i <- 0 until edgeTree.length) {
      array = array.updated(i, bow(edgeTree(i)))
    }
    array
  }


  def bow(edgeTree: EdgeTree): Seq[Float] = {
    val array = bow(edgeTree.edgeOperation) ++ stackPOS(edgeTree.getOperation()) ++ stackFeatures(edgeTree.getOperation())
    array
  }

  def bowTreeSize(): Int = {
    bowEdgeSize() + posDictionary.size + featureDictionary.size
  }

  override def inputSize(): Int = {
    lemmaDictionary.size + posDictionary.size + featureDictionary.size + operationMap.size
  }

  def bow(edgeOperation: EdgeOperation): Seq[Float] = {
    bow(edgeOperation.getEdge()) ++ vector(operationMap, edgeOperation.operation)
  }

  def stackPOS(operation: Operation): Seq[Float] = {
    val posArray = operation.stack.map(sw => posDictionary(sw.pos))
    vector(posDictionary.size, posArray)
  }

  def stackFeatures(operation: Operation): Seq[Float] = {
    val featureArray = operation.stack.flatMap(sw => sw.features.map(feature => featureDictionary(feature)))
    vector(featureDictionary.size, featureArray)
  }

  def bow(edge: Edge): Seq[Float] = {
    val posPair = vector(posDictionary.size, edge.key.srcPOS, edge.key.dstPOS)
    val lemmaPair = vector(lemmaDictionary.size, edge.key.srcLemma, edge.key.dstLemma)
    val featurePair = vector(featureDictionary.size, edge.key.srcFeatures, edge.key.dstFeatures)
    posPair ++ lemmaPair ++ featurePair
  }

  def bowEdgeSize(): Int = {
    posDictionary.size + lemmaDictionary.size + featureDictionary.size + operationMap.size
  }

  def vector(size: Int, key: Int): Seq[Float] = {
    var array = Seq.fill[Float](size)(0f)
    array = array.updated(key, 1f)
    array
  }

  def vector(map: Map[String, Int], key: String): Seq[Float] = {
    var array = Seq.fill[Float](map.size)(0f)
    array = array.updated(map(key), 1f)
    array
  }

  def vector(size: Int, keySrc: Int, keyDst: Int): Seq[Float] = {
    var array = Seq.fill[Float](size)(0f)
    array = array.updated(keySrc, 1f)
    array = array.updated(keyDst, 1f)
    array
  }

  def vector(size: Int, keySrc: Seq[Int], keyDst: Seq[Int]): Seq[Float] = {
    var array = Seq.fill[Float](size)(0f)
    keySrc.foreach(i => {
      array = array.updated(i, 1f)
    })
    keyDst.foreach(i => {
      array = array.updated(i, 1f)
    })
    array
  }

  def vector(size: Int, context: Seq[Int]): Seq[Float] = {
    var array = Seq.fill[Float](size)(0f)
    context.foreach(i => {
      array = array.updated(i, 1f)
    })
    array
  }
}
