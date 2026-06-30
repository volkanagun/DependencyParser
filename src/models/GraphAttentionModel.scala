package models

import data.{DependencyParse, Edge, EdgeGraph, EdgeTree, Score, Sentence}
import experiments.Params
import nn.NNGraphAttention
import org.bytedeco.pytorch.{InputArchive, OutputArchive}
import torch.optim.Adam
import torch.{Float32, Tensor}

import java.io.File
import scala.collection.parallel.CollectionConverters.ArrayIsParallelizable

class GraphAttentionModel(params: Params) extends SparseForwardModel(params) {

  val maxVertexSize = 100
  override lazy val model: NNGraphAttention = loadGraphModel()

  override def inputSize(): Int = {
    featureDictionary.size
  }

  override def score(edgeTree: EdgeTree, topEdges: Int): Option[Edge] = {
    val array = featureLast(Array(edgeTree))
    val features = toGraphFeatureTensor(array).unsqueeze(0).asInstanceOf[Tensor[Float32]]
    val adjacency = toGraphAdjacencyTensor(array).unsqueeze(0).asInstanceOf[Tensor[Float32]]
    val valid = torch.noGrad {
      model(features, adjacency).squeeze().item match {
        case value: Number => value.floatValue()
        case value => value.toString.toFloat
      }
    }

    if (valid > params.nnThreshold) Some(new Edge(edgeTree.getKey(), new Score(0, 1, valid)))
    else None
  }

  def createGraphModel(): NNGraphAttention = {
    new NNGraphAttention(inputSize(), params.nnEmbeddingSize)
  }

  def loadGraphModel(): NNGraphAttention = {
    val module = createGraphModel()
    if (params.binaryExists(modelname) && params.nnLoad) {
      val fname = params.binaryFilename(modelname)
      println("Loading from " + fname)

      val archive = new InputArchive()
      archive.load_from(fname)
      module.load(archive)
    }
    module
  }

  override def saveModel(): this.type = {
    val fname = params.binaryFilename(modelname)
    val saveFileForInference = new File(fname)
    Option(saveFileForInference.getParentFile).foreach(_.mkdirs())

    val archive = new OutputArchive()
    model.save(archive)
    archive.save_to(fname)
    this
  }

  def optimizeGraph(trainingDataset: => Iterator[(Tensor[Float32], Tensor[Float32], Tensor[Float32])]): NNGraphAttention = {
    val optimizer = new Adam(model.parameters, params.nnLearningRate)

    for (_ <- 0 until params.nnEpocs) {
      trainingDataset.foreach { case (features, adjacency, label) =>
        optimizer.zeroGrad()
        val loss = model.loss(features, adjacency, label)
        loss.backward()
        optimizer.step()
      }
    }

    model
  }

  def graphIterator(samples: Array[(Seq[Seq[Seq[Float]]], Seq[Float])]): Iterator[(Tensor[Float32], Tensor[Float32], Tensor[Float32])] = {
    samples.iterator.map { case (input, output) =>
      val features = toGraphFeatureTensor(input).unsqueeze(0).asInstanceOf[Tensor[Float32]]
      val adjacency = toGraphAdjacencyTensor(input).unsqueeze(0).asInstanceOf[Tensor[Float32]]
      val label = torch.Tensor[Float](Seq[Seq[Float]](output.toSeq)).asInstanceOf[Tensor[Float32]]
      (features, adjacency, label)
    }
  }

  override def train(array: Array[Sentence]): this.type = {
    val samples = array.par.filter(sentence => sentence.words.length < params.maxTokenLength)
      .flatMap(sentence => tryBlock(supervised(sentence)))
      .flatMap(sentences => sentences)
      .toArray

    if (samples.nonEmpty) {
      optimizeGraph(graphIterator(samples))
    }

    this
  }

  override def expand(array: Array[Sentence]): this.type = {
    val samples = array.par.filter(sentence => sentence.words.length < params.maxTokenLength)
      .flatMap(sentence => tryBlock(supervised(sentence)))
      .flatMap(sentences => sentences)
      .toArray

    if (samples.nonEmpty) {
      optimizeGraph(graphIterator(samples))
    }

    this
  }

  override def featureSize(): Int = 2

  override def labelSize(): Int = 1

  override def featureTensor(inputs: Seq[Seq[Seq[Float]]]): Seq[Tensor[Float32]] = {
    Array(toGraphFeatureTensor(inputs), toGraphAdjacencyTensor(inputs))
  }

  override def featureLast(edgeTrees: Array[EdgeTree]): Seq[Seq[Seq[Float]]] = {
    val edgeTree = edgeTrees.last
    val adjacencyList = edgeTree.getAdjacencyList()
    val featureList = edgeTree.getFeatures()
      .map(features => vector(featureDictionary.size, features))

    val totalRange = adjacencyList.length + 1

    val paddingRange = Range(0, 1)
    val paddingZeros = paddingRange.map(_ => 0f)
    val paddingAdjacency = paddingRange.map(_ => Seq.fill[Float](totalRange)(0f))
    val paddingFeature = paddingRange.map(_ => Seq.fill[Float](featureDictionary.size)(0f))

    val modifiedList = adjacencyList.map(array => array ++ paddingZeros)
    val finalAdjacency = modifiedList ++ paddingAdjacency
    val finalFeature = featureList ++ paddingFeature
    val maxVertexFeature = Seq(Seq(maxVertexSize.toFloat))
    Seq(finalFeature, finalAdjacency, maxVertexFeature)
  }

  def featureScore(edgeTrees: Array[EdgeTree]): Seq[Seq[Seq[Float]]] = {
    val edgeTree = edgeTrees.last
    val adjacencyList = edgeTree.getAdjacencyList()
    val featureList = edgeTree.getFeatures()
      .map(features => vector(featureDictionary.size, features))

    Seq(featureList, adjacencyList)
  }

  private def toGraphFeatureTensor(input: Seq[Seq[Seq[Float]]]): Tensor[Float32] = {
    torch.Tensor[Float](input(0)).asInstanceOf[Tensor[Float32]]
  }

  private def toGraphAdjacencyTensor(input: Seq[Seq[Seq[Float]]]): Tensor[Float32] = {
    torch.Tensor[Float](input(1)).asInstanceOf[Tensor[Float32]]
  }
}
