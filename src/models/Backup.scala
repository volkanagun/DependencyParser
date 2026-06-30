/*package models


import com.intel.analytics.bigdl
import com.intel.analytics.bigdl.dataset.{DataSet, MiniBatch, Sample, SampleToMiniBatch}
import com.intel.analytics.bigdl.dllib.nn._
import com.intel.analytics.bigdl.optim.{Adam, OptimMethod, Optimizer, Trigger}
import com.intel.analytics.bigdl.tensor.Tensor
import com.intel.analytics.bigdl.utils.Engine
import com.intel.analytics.bigdl.visualization.{TrainSummary, ValidationSummary}
import com.intel.analytics.bigdl.{Criterion, DataSet}
import data._
import experiments.Params
import org.apache.log4j.{Level, Logger}
import org.apache.spark.{SparkConf, SparkContext}

class SparseForwardModel(params: Params) extends FrequencyModel(params) {

  var operationMap = Map("LEFT" -> 0, "RIGHT" -> 1, "SHIFT" -> 2, "root" -> 3)


  def createModel(): bigdl.Module[Float] = {
    val insize = inputSize()
    val input = Input[Float]()
    val model = Sequential[Float]()
      .add(Linear[Float](inputSize = insize, outputSize = params.nnHiddenSize))
      .add(ReLU[Float]())
      .add(Linear[Float](params.nnHiddenSize, 1))
      .add(Sigmoid[Float]()).inputs(input)
    Graph(Array(input), Array(model))
  }

  def optimizationMethod(): OptimMethod[Float] = new Adam(learningRate = 1e-4, learningRateDecay = 0.0, beta1 = 0.9, beta2 = 0.999, Epsilon = 1e-8)

  def optimizationCriteria(): Criterion[Float] = BCECriterion[Float]()

  def optimize(dataSet: => DataSet[MiniBatch[Float]], epocs: Int): bigdl.Module[Float] = {
    val logdir = "/tmp/mylogdir"
    val appName = "myapp"
    val trainSummary = TrainSummary(logdir, appName)
      .setSummaryTrigger("Loss", Trigger.severalIteration(1))
      .setSummaryTrigger("LearningRate", Trigger.severalIteration(1))
    val validationSummary = ValidationSummary(logdir, appName)
    var model = createModel()

    val optimizer = Optimizer(
      model = model,
      dataset = dataSet,
      criterion = optimizationCriteria()
    )


    optimizer.setTrainSummary(trainSummary)
    optimizer.setValidationSummary(validationSummary)

    model = optimizer
      .setOptimMethod(optimizationMethod())
      .setEndWhen(Trigger.maxEpoch(epocs))
      .optimize()

    model
  }

  def initSpark(): SparkContext = {

    System.setProperty("bigdl.localMode", "true")
    System.setProperty("bigdl.coreNumber", s"${params.nnCoreSize}")


    Logger.getLogger("org").setLevel(Level.OFF)
    Logger.getLogger("akka").setLevel(Level.OFF)
    val sconf = new SparkConf()
      .setAppName("Oracle Parser")
      .set("spark.task.maxFailures", "1")
      .setMaster(s"local[${params.nnCoreSize}]")
      .set("spark.default.parallelism", s"${params.nnCoreSize * 2}")
      .set("spark.sql.codegen", "true")
      .set("spark.sql.tungsten.enabled", "true")
      .set("log4j.rootCategory", "WARN")
      .set("spark.driver.maxResultSize", "128g")
      .set("spark.driver.memory", "132g")
      .set("spark.executor.memory", "132g")
      .set("spark.ui.showConsoleProgress", "true")

      .set("spark.rdd.compress", "true")
      .set("spark.shuffle.reduceLocality.enabled", "false")
      .set("spark.speculation", "false")
      .set("spark.shuffle.blockTransferService", "nio")
      .set("spark.scheduler.minRegisteredResourcesRatio", "1.0")
      .set("spark.memory.fraction", "0.4")
      .set("spark.network.timeout", "5000s")

    val conf: SparkConf = Engine.createSparkConf(sconf)

    val sc = SparkContext.getOrCreate(conf)

    Engine.init

    sc
  }

  override def train(array: Array[Sentence]): this.type = {

    val sc = initSpark()

    val trainingData = array.filter(sentence=> sentence.words.length < 5).flatMap(sentence => supervised(sentence))
    val rdd = sc.parallelize(trainingData).map[Sample[Float]](pair=>{
      val tensorIn = Tensor[Float](pair._1, Array(pair._1.length))
      val tensorOut = Tensor[Float](pair._2, Array(pair._2.length))
      Sample[Float](Array[Tensor[Float]](tensorIn), Array[Tensor[Float]](tensorOut))
    })
    val ds = DataSet.rdd[Sample[Float]](rdd).transform(SampleToMiniBatch(params.nnBatchSize))
    optimize(ds, params.nnEpocs)
    this
  }


  def supervised(sentence: Sentence): Array[(Array[Float], Array[Float])] = {
    //parse sentence mark true / false
    println("Parsing sentence: "+sentence.text)
    val insize = inputSize()
    val originalGraph = toGraph(sentence)
    val predictedParses = new DependencyParse(this, sentence, 3, 5, 10).parseBeamPairs(20000)
    val inputOutput = predictedParses.flatMap { case (sequence, graph) => {
      val output = if (supervisedLabel(originalGraph, graph)) Array(1f) else Array(0f)
      sequence.sliding(params.nnWindowSize, 1).map(sequence => {
        (bowSequence(sequence).flatten.take(insize), output)
      })
    }
    }

    inputOutput
  }

  def supervisedLabel(originalGraph: EdgeGraph, predictedGraph: EdgeGraph): Boolean = {

    val labelMap = toLabelMap()
    val originalLAS = originalGraph.toLAS()
    val predictedLAS = predictedGraph.toLAS()
    var t = true

    originalLAS.foreach { case ((osrc, odst), olabel) => {
      val plabel = predictedLAS.getOrElse((osrc, odst), 0)
      val ostr = labelMap(olabel)
      val pstr = labelMap(plabel)

      if (olabel != plabel) {
        t = false
      }
    }
    }

    t
  }

  def bowSequence(edgeTree: Array[EdgeTree]): Array[Array[Float]] = {
    val crrSize = bowTreeSize()
    var array = Array.fill[Array[Float]](edgeTree.length)(Array.fill[Float](crrSize)(0f))
    for (i <- 0 until edgeTree.length) {
      array(i) = bow(edgeTree(i))
    }
    array
  }


  def bow(edgeTree: EdgeTree): Array[Float] = {
    val array = bow(edgeTree.edgeOperation) ++ stackPOS(edgeTree.getOperation()) ++ stackFeatures(edgeTree.getOperation())
    array
  }

  def bowTreeSize(): Int = {
    bowEdgeSize() + posDictionary.size + featureDictionary.size
  }

  override def inputSize(): Int = {
    500//params.nnWindowSize * bowTreeSize()
  }

  def bow(edgeOperation: EdgeOperation): Array[Float] = {
    bow(edgeOperation.getEdge()) ++ vector(operationMap, edgeOperation.operation)
  }

  def stackPOS(operation: Operation): Array[Float] = {
    val posArray = operation.stack.map(sw => posDictionary(sw.pos))
    vector(posDictionary.size, posArray)
  }

  def stackFeatures(operation: Operation): Array[Float] = {
    val featureArray = operation.stack.flatMap(sw => sw.features.map(feature => featureDictionary(feature)))
    vector(featureDictionary.size, featureArray)
  }

  def bow(edge: Edge): Array[Float] = {
    val posPair = vector(posDictionary.size, edge.key.srcPOS, edge.key.dstPOS)
    val lemmaPair = vector(lemmaDictionary.size, edge.key.srcLemma, edge.key.dstLemma)
    val featurePair = vector(featureDictionary.size, edge.key.srcFeatures, edge.key.dstFeatures)
    posPair ++ lemmaPair ++ featurePair
  }

  def bowEdgeSize(): Int = {
    posDictionary.size + lemmaDictionary.size + featureDictionary.size
  }

  def vector(size: Int, key: Int): Array[Float] = {
    val array = Array.fill[Float](size)(0f)
    array(key) = 1f
    array
  }

  def vector(map: Map[String, Int], key: String): Array[Float] = {
    val array = Array.fill[Float](map.size)(0f)
    array(map(key)) = 1f
    array
  }

  def vector(size: Int, keySrc: Int, keyDst: Int): Array[Float] = {
    val array = Array.fill[Float](size)(0f)
    array(keySrc) = 1f
    array(keyDst) = 1f
    array
  }

  def vector(size: Int, keySrc: Array[Int], keyDst: Array[Int]): Array[Float] = {
    val array = Array.fill[Float](size)(0f)
    keySrc.foreach(i => {
      array(i) == 1f
    })
    keyDst.foreach(i => {
      array(i) == 1f
    })
    array
  }

  def vector(size: Int, context: Array[Int]): Array[Float] = {
    val array = Array.fill[Float](size)(0f)
    context.foreach(i => {
      array(i) == 1f
    })
    array
  }

  def print(message: String, crr: Int, length: Int, loss: Double): Unit = {
    val incomplete = '░'
    val complete = '█'
    val maxLength = 200
    val indice = (crr * maxLength) / length

    val builder = new java.lang.StringBuilder
    Array.tabulate(maxLength)(_ => incomplete).foreach(builder.append(_))
    builder.append("Loss: " + loss)
    //System.out.println(message)
    for (i <- 0 until indice) {
      builder.replace(i, i + 1, String.valueOf(complete))
      val progressBar = "\r" + builder
      System.out.print(progressBar)
    }
  }

}
*/