package models
import data.{EdgeGraph, LabeledVertex, RandomWalk}
import experiments.Params

import scala.util.Random

class GraphEmbeddingModel(params:Params, val p:Double, val q:Double) extends FrequencyModel(params) {

  val random = new Random(17)

  def randomWalk(edgeGraph: EdgeGraph):Array[RandomWalk] = {
    edgeGraph.toLabeledVertices().flatMap(vertex=> {
      for (i<-0 until 3) yield new RandomWalk(randomWalk(edgeGraph,vertex, 0))
    })
  }

  def randomBFSWalk(edgeGraph: EdgeGraph):Array[RandomWalk] = {
    edgeGraph.toLabeledVertices().flatMap(vertex=> {
      for (i<-0 until 3) yield new RandomWalk(randomBFSWalk(edgeGraph,vertex, 0))
    })
  }

  protected def randomWalk(edgeGraph: EdgeGraph, vertex:LabeledVertex, count:Int):Array[LabeledVertex] = {
    if (count < params.nwalks) {
      val neighbours = edgeGraph.getNeighbors(vertex).filter(_ => random.nextBoolean())
      neighbours.flatMap(neighbour => randomWalk(edgeGraph, neighbour, count + 1))
    }
    else {
      Array(vertex)
    }
  }

 protected def randomBFSWalk(edgeGraph: EdgeGraph, vertex:LabeledVertex, count:Int):Array[LabeledVertex] = {
    if (count < params.nwalks) {
      val neighbours = edgeGraph.getNeighbors(vertex)
      val backward = neighbours.filter(nvertex=> nvertex.index < vertex.index)
      val forward = neighbours.filter(nvertex=> nvertex.index > vertex.index)
      val target = randomFlip(backward, forward)
      randomBFSWalk(edgeGraph, target, count + 1)
    }
    else {
      Array(vertex)
    }
  }

  protected def randomFlip(backward:Array[LabeledVertex], forward:Array[LabeledVertex]):LabeledVertex={
    val total = p + q
    val countBackward = math.round(10 * p/(total)).toInt
    val countForward = math.round(10 * q/(total)).toInt
    val array = Range(0, countBackward).flatMap(_ => backward) ++ Range(0, countForward)
      .flatMap(_ => forward)
    val shuffled = Random.shuffle(array.toList).head
    shuffled
  }

  //give current graph -> next graph
  //sequential distance

}
