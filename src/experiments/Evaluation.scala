package experiments

import data.{DepthTree, EdgeGraph, Sentence}
import models.FrequencyModel

import java.io.{File, PrintWriter}
import scala.collection.parallel.CollectionConverters.{ArrayIsParallelizable, ImmutableIterableIsParallelizable}


class Evaluation(labelMap: Map[Int, String], val params: Params, val evalType: String) {


  case class Key(val i:Int, val j:Int)

  //LAS Evaluation
  var tpMap = Map[String, Double]()
  var fpMap = Map[String, Double]()
  var scoreMap = Map[Int, Array[Double]]()

  var originalCount = Map[String, Double]()
  var predictedCount = Map[String, Double]()

  val labelStrMap = labelMap.map(_.swap)
  var confusionMatrix = Map[Key, Double]() //Array.fill[Array[Double]](labelMap.size)(Array.fill[Double](labelMap.size)(0d))



  var tpRate = 0.0d
  var fpRate = 0.0d
  var accuracy = 0.0d

  //Unlabelled evaluation

  var totalTime = 0d
  var sentenceCount = 0d
  var predictedEdgeCount = 0d
  var originalEdgeCount = 0d
  var trueSentenceCount = 0d


  def incrementConfusion(predicted: String, original: String): this.type = {
    val pindex = labelStrMap(predicted)
    val oindex = labelStrMap(original)
    val key = Key(pindex, oindex)
    confusionMatrix = confusionMatrix.updated(key, confusionMatrix.getOrElse(key, 0d)+1d)
    this
  }

  def evaluateLAS(time: Double, original: EdgeGraph, predicted: EdgeGraph): this.type = {
    val originalLAS = original.toLAS()
    val predictedLAS = predicted.toLAS()
    var t = true

    originalLAS.foreach { case ((osrc, odst), olabel) => {
      val plabel = predictedLAS.getOrElse((osrc, odst), 0)
      val ostr = labelMap(olabel)
      val pstr = labelMap(plabel)

      incrementConfusion(pstr, ostr)
      originalCount = originalCount.updated(ostr, originalCount.getOrElse(ostr, 0d) + 1d)
      predictedCount = predictedCount.updated(pstr, predictedCount.getOrElse(pstr, 0d) + 1d)

      if (olabel == plabel) {
        tpMap = tpMap.updated(ostr, tpMap.getOrElse(ostr, 0d) + 1d)
      }
      else {
        fpMap = fpMap.updated(pstr, fpMap.getOrElse(pstr, 0d) + 1d)
        t = false
      }
    }
    }


    if (t) trueSentenceCount += 1

    sentenceCount += 1
    totalTime += time
    predictedEdgeCount += predictedLAS.size
    originalEdgeCount += originalLAS.size

    this
  }

  def evaluateTop(original: EdgeGraph, predicted: EdgeGraph): Boolean = {
    val originalUAS = original.toUAS()
    val predictedUAS = predicted.toUAS()
    var t = true



    originalUAS.foreach { case (pair, otarget) => {

      val ptarget = predictedUAS.getOrElse(pair, -1)
      if (ptarget != otarget) t = false
    }
    }

    predictedUAS.foreach { case (pair, ptarget) => {

      val otarget = originalUAS.getOrElse(pair, -1)
      if (ptarget != otarget) t = false
    }
    }

    t
  }

  def evaluateTop(original: EdgeGraph, predictedGraphs: Array[EdgeGraph]): this.type = {
    val t = predictedGraphs.exists(graph => evaluateTop(original, graph))
    if (t) {
      trueSentenceCount += 1
    }

    sentenceCount += 1
    this
  }

  def evaluateUAS(time: Double, original: EdgeGraph, predicted: EdgeGraph): this.type = {
    val originalUAS = original.toUAS()
    val predictedUAS = predicted.toUAS()
    var t = true
    originalUAS.foreach { case (osrc, odst) => {
      val pdst = predictedUAS.getOrElse(osrc, -1)
      val odstStr = labelMap.getOrElse(original.getVertex(odst).id, "none")
      val pdstStr = labelMap.getOrElse(original.getVertex(pdst).id, "none")

      incrementConfusion(pdstStr, odstStr)
      originalCount = originalCount.updated(odstStr, originalCount.getOrElse(odstStr, 0d) + 1d)
      predictedCount = predictedCount.updated(pdstStr, predictedCount.getOrElse(pdstStr, 0d) + 1d)

      if (odst == pdst) {
        tpMap = tpMap.updated(odstStr, tpMap.getOrElse(odstStr, 0d) + 1d)
      }
      else {
        fpMap = fpMap.updated(pdstStr, fpMap.getOrElse(pdstStr, 0d) + 1d)
        t = false
      }
    }
    }


    if (t) trueSentenceCount += 1

    sentenceCount += 1
    totalTime += time
    predictedEdgeCount += predictedUAS.size
    originalEdgeCount += originalUAS.size

    this
  }

  def isUAS(): Boolean = {
    "UAS".equals(evalType)
  }

  def isLAS(): Boolean = {
    "LAS".equals(evalType)
  }

  def isTop(): Boolean = {
    "TOP".equals(evalType)
  }

  def save(): Unit = {
    val fname = params.resultFilename(evalType)
    new File(params.resultFolder()).mkdirs()

    val pw = new PrintWriter(fname)
    pw.println("<?xml version=\"1.0\" encoding=\"UTF-8\"?>")
    pw.println("<ROOT>")
    pw.println(params.toXML())
    if (isTop()) pw.println(toTopXML())
    else pw.println(toXML())
    pw.println("</ROOT>")
    pw.close()
  }

  def exists(): Boolean = {
    new File(params.resultFilename(evalType)).exists()
  }


  def summary(): this.type = {
    //Calculate rates
    tpMap.foreach { case (item, count) => {
      tpRate += count / originalEdgeCount
    }}

    fpMap.foreach { case (item, count) => {
      fpRate += count / predictedEdgeCount
    }}

   /* scoreMap = confusionMatrix.zipWithIndex.toList.par.map{case(predictions, cindex)=>{
      val tp = predictions(cindex)
      val fp = predictions.zipWithIndex.filter{case(count, pindex)=> cindex !=pindex}
        .map(_._1)
        .sum
      val tn = confusionMatrix.zipWithIndex.filter {case(_, pindex)=> cindex!=pindex}
        .map{case(predictions, index) => predictions(index)}.sum
      val fn = confusionMatrix.zipWithIndex.filter {case(_, pindex)=> cindex!=pindex}
        .map{case(predictions, index) => predictions.zipWithIndex.filter{case(_, pindex)=> pindex != index}
          .map {case(count, pindex)=> count}.sum}.sum
      ( cindex -> Array(tp, fp, tn, fn))
    }}.toArray.toMap*/

    scoreMap = confusionMatrix.toArray.par.map{case(key, score)=>{
      val src = key.i
      val dst = key.j
      val tp = if(src == dst) score else 0
      val fp = confusionMatrix.filter{case(key, score)=> src !=key.j}
        .map(_._2)
        .sum
      val tn = confusionMatrix.filter {case(key, score)=> src!=key.j && key.i == key.j}
        .map(_._2).sum

      val fn = confusionMatrix.filter {case(key, score)=> src!=key.j && key.i != key.j}
        .map(_._2).sum

      (src-> Array(tp, fp, tn, fn))
    }}.toArray.toMap

    accuracy = scoreMap.map{case(_, Array(tp, fp, tn, fn))=> (tp+tn)/(tp+tn+fp+fn)}.sum / scoreMap.size

    totalTime = totalTime / sentenceCount
    this
  }

  def toXML(): String = {
    "<RESULTS>\n" +
      toXML("EVALUATION", evalType) +
      toXML("PARSE_TIME", totalTime) +
      "<SCORES>\n" +
      toXML("SENTENCE_COUNT", sentenceCount) +
      toXML("ACCURACY", accuracy) +
      toXML("SENTENCE_ACCURACY", trueSentenceCount / sentenceCount) +
      toXML("TPRATE", tpRate) +
      toXML("FPRATE", fpRate) +
      "</SCORES>\n" +
      "<TRUE_POSITIVES>\n" +
      tpMap.map { case (label, score) => toXML(label, score) }.mkString("") +
      "</TRUE_POSITIVES>\n" +
      "<FALSE_POSITIVES>\n" +
      fpMap.map { case (label, score) => toXML(label, score) }.mkString("") +
      "</FALSE_POSITIVES>\n" +
      "<CONFUSION>\n" +
      confusionMatrix.map { case (key, score) => {
          "<CONFUSION PREDICTION=\"" + labelMap(key.i) + "\" ORIGINAL=\"" + labelMap(key.j) + "\" COUNT=\"" + score + "\"/>"
      }}.mkString("\n") +
      "</CONFUSION>\n" +
      "</RESULTS>"
  }

  def toTopXML(): String = {
    "<RESULTS>\n" +
      "<SCORES>\n" +
      toXML("SENTENCE_ACCURACY", trueSentenceCount / sentenceCount) +
      "</SCORES>\n" +
      "</RESULTS>"
  }

  def toXML(label: String, score: Double): String = {
    "<SCORE LABEL=\"" + label + "\" SCORE=\"" + score + "\"/>\n"
  }

  def toXML(label: String, value: String): String = {
    "<RESULT LABEL=\"" + label + "\" VALUE=\"" + value + "\"/>\n"
  }
}
