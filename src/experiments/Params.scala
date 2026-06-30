package experiments

import java.io.File

class Params extends Serializable {
  var vertexEmbeddingSize = 100

  var maxVertexSize = 5000
  var nnHiddenSize = 100
  var nnEmbeddingSize = 10
  var nnWindowSize = 100000
  var nnBatchSize = 2
  var nnEpocs = 1
  var nnIncrementalEpocs = 1
  var nnThreshold = 0.4
  var nnLearningRate = 1e-3
  var nnCoreSize = 1
  var nnLoad = true
  var nntype = torch.float32

  var approaches = Array("Supervised", "Semisupervised", "Incremental")
  var models = Array(/*"Frequency",*/ /*"Lineer", */"Attention"/*, "Convolution"*/)
  var targets = Array("graph", "edge")
  var languages = Array("english", "turkish", "german", "hungarian")

  var approach = "Supervised"
  var model = "Frequency"
  var target = "edge"
  var language = "english"



  var binaryFolder = "resources/binary/"

  var sentenceSizes = Array(1000, 1000)
  var maxSentences = 100000
  var maxTokenLength = 3

  var maxDepth = 1
  var topEdges = 1
  var topParses = 1
  var topResults = 5
  var nwalks = 10

  def resultFilename(name: String): String = {
    "resources/results/" + language + "/" + model + "/" + hashCode() + "-" + name + ".xml"
  }
  def binaryFilename(name: String): String = {
    "resources/binary/" + hashCode() + "-" + name + ".bin"
  }

  def sentencesFilename():String={
    "resources/text/"+language+"/sentences.txt"
  }

  def binaryWeightFilename(name: String): String = {
    "resources/binary/" + hashCode() + "-" + name + ".crc"
  }

  def binaryExists(name: String): Boolean = {
    new File(binaryFilename(name)).exists()
  }

  def resultFolder(): String = {
    "resources/results/" + language + "/" + model + "/"
  }

  def resultExists(name: String): Boolean = {
    new File(resultFilename(name)).exists()
  }


  def copy():Params={
    val p = new Params()
    p.sentenceSizes = sentenceSizes
    p.models = models
    p.approaches = approaches
    p.topParses = topParses
    p.maxTokenLength = maxTokenLength
    p.topEdges = topEdges
    p.topResults = topResults
    p.maxDepth = maxDepth
    p.nnWindowSize = nnWindowSize
    p.nnEpocs = nnEpocs
    p.nnThreshold = nnThreshold
    p.nnCoreSize = nnCoreSize
    p.nnBatchSize = nnBatchSize
    p.nnHiddenSize = nnHiddenSize
    p.nnEmbeddingSize = nnEmbeddingSize
    p.nnLoad = nnLoad
    p.nnIncrementalEpocs = nnIncrementalEpocs
    p.nnWindowSize = nnWindowSize
    p.nnIncrementalEpocs = nnIncrementalEpocs
    p
  }
  def toXML(item: String, value: String): String = {
    "<PARAMS LABEL=\"" + item + "\" VALUE=\"" + value + "\"/>\n"
  }

  def toXML(): String = {

    var line = ""
    line += "<GENERAL_PARAMETERS>\n"
    line += toXML("APPROACH", approach)
    line += toXML("MODEL", model)
    line += toXML("TARGET", target)
    line += toXML("LANGUAGE", language)
    line += toXML("MAX_SENTENCES", maxSentences.toString)
    line += toXML("MAX_CANDIDATE_GRAPHS", topParses.toString)
    line += toXML("MAX_CANDIDATE_EDGES", topEdges.toString)
    line += "</GENERAL_PARAMETERS>\n"

    line += "<MODEL_PARAMETERS>\n"
    line += toXML("EMBEDDING_SIZE", vertexEmbeddingSize.toString)
    line += toXML("RANDOM_WALKS_SIZE", nwalks.toString)
    line += "</MODEL_PARAMETERS>"

    line
  }

  def treebankFile(): String = {
    "resources/dependency/training/" + language + "/"
  }

  def testTreebankFile(): String = {
    "resources/dependency/testing/" + language + "/"
  }

  def isSupervised(): Boolean = {
    "Supervised".equals(approach)
  }

  def isSemisupervised(): Boolean = {
    "Semisupervised".equals(approach)
  }
  def isIncremental(): Boolean = {
    "Incremental".equals(approach)
  }

  def isFrequency(): Boolean = {
    "Frequency".equals(model)
  }

  def isLineer(): Boolean = {
    "Lineer".equals(model)
  }

  def isAttention(): Boolean = {
    "Attention".equals(model)
  }

  def isConvolution(): Boolean = {
    "Convolution".equals(model)
  }

  def isGraph(): Boolean = {
    "graph".equals(target)
  }

  def isEdge(): Boolean = {
    "edge".equals(target)
  }

  private def canEqual(other: Any): Boolean = other.isInstanceOf[Params]

  override def equals(other: Any): Boolean = {
    other match {
      case that: Params =>
        that.canEqual(this) &&
          vertexEmbeddingSize == that.vertexEmbeddingSize &&
          approach == that.approach &&
          model == that.model &&
          target == that.target &&
          language == that.language &&
          maxSentences == that.maxSentences &&
          nwalks == that.nwalks
      case _ => false
    }
  }

  override def hashCode(): Int = {
    val state = Seq(vertexEmbeddingSize, approach, model, target, language, maxSentences, maxTokenLength, topParses, topEdges, maxDepth, nwalks)
    state.map(_.hashCode()).foldLeft(0)((a, b) => 31 * a + b)
  }
}