package data

import scala.collection.mutable






class EdgeTree(val edgeOperation: EdgeOperation, val depthTree: DepthTree) extends Ordered[EdgeTree] {

  var children = Set[EdgeTree]()
  var parent: EdgeTree = null
  var edgeGraph: EdgeGraph = null

  def getOperation(): Operation = {
    depthTree.operation
  }


  def getFeatures():Seq[Seq[Int]]={
    if(edgeGraph!=null)  edgeGraph.toVertexFeatures()
    else Seq()
  }
  def getAdjacencyList():Seq[Seq[Float]]={
    if(edgeGraph!=null)  edgeGraph.toAdjacencyList()
    else Seq()
  }

  def getVertices(): Set[Vertex] = {
    if (edgeGraph != null) {
      edgeGraph.vertices
    }
    else {
      Set()
    }
  }

  def getSourceMap(): Map[Vertex, Array[EdgeOperation]] = {
    if (edgeGraph != null) {
      edgeGraph.sourceMap
    }
    else {
      Map()
    }
  }

  def getDestinationMap(): Map[Vertex, Array[EdgeOperation]] = {
    if (edgeGraph != null) {
      edgeGraph.destinationMap
    }
    else {
      Map()
    }
  }

  def getGraph(): EdgeGraph = {
    edgeGraph
  }

  def getParent(): EdgeTree = {
    parent
  }

  def hasParent(): Boolean = {
    parent != null
  }

  def getKey(): Key = {
    edgeOperation.getKey()
  }

  def isShift(): Boolean = {
    edgeOperation != null && edgeOperation.isShift()
  }

  def setParent(edgeTree: EdgeTree): this.type = {
    parent = edgeTree
    this
  }

  def setEdge(edge: Edge): this.type = {
    this.edgeOperation.setEdge(edge)
    this
  }

  def copy(): EdgeTree = {
    new EdgeTree(edgeOperation.copy(), depthTree.copy())
      .setParent(parent)
      .setGraph(edgeGraph)
  }

  def reachedIndex(targetIndex: Int): Boolean = {
    depthTree.index == targetIndex
  }

  def getSource(): Int = {
    edgeOperation.getSource()
  }

  def getSourceVertex(): Vertex = {
    edgeOperation.getSourceVertex()
  }

  def getDestination(): Int = {
    edgeOperation.getDestination()
  }

  def getDestinationVertex(): Vertex = {
    edgeOperation.getDestinationVertex()
  }

  def getDepthTree(): DepthTree = {
    depthTree
  }

  def getEdge(): Edge = {
    edgeOperation.getEdge()
  }

  def getOperationScore(): Double = {
    edgeOperation.getScore()
  }

  def getUASScore(): Double = {
    edgeGraph.getUASScore()
  }

  def getLASScore(): Double = {
    edgeGraph.getLASScore()
  }

  def getTotalScore(): Double = {
    edgeGraph.getUASScore() + edgeGraph.getLASScore()
  }

  override def compare(that: EdgeTree): Int = {
    that.edgeOperation.compare(edgeOperation)
  }

  def addChild(childTree: EdgeTree): this.type = {
    children = children + childTree
    this
  }

  def setGraph(crrGraph: EdgeGraph): this.type = {
    edgeGraph = crrGraph
    this
  }

  override def hashCode(): Int = edgeOperation.hashCode()


}

class EdgeGraph(val vertices: Set[Vertex], var sourceMap: Map[Vertex, Array[EdgeOperation]],
                var destinationMap: Map[Vertex, Array[EdgeOperation]]) {

  var scoreUAS: Double = 1d
  var scoreLAS: Double = 1d

  def this(rootVertex: Vertex) = {
    this(Set(rootVertex), Map(), Map())
  }

  def setUASScore(weight: Double): this.type = {
    this.scoreUAS = weight
    this
  }


  def setLASScore(weight: Double): this.type = {
    this.scoreLAS = weight
    this
  }

  def toNeighbourList(vertices:Seq[Vertex], vertex:Vertex):Seq[Float]={
    var neighbour = Seq.fill[Float](vertices.length)(0f)

    if(sourceMap.contains(vertex)){
      sourceMap(vertex).map(operation=> vertices.indexOf(operation.getDestinationVertex())).foreach(index=>{
        neighbour = neighbour.updated(index, 1f)
      })
    }
    neighbour
  }

  def toVertexFeatures():Seq[Seq[Int]]={
    val vertexArray = vertices.toSeq
    vertexArray.map(vertex=>{
      vertex.features.toSeq
    })
  }

  def toAdjacencyList():Seq[Seq[Float]]={
    val vertexArray = vertices.toSeq
    vertexArray.zipWithIndex.map(vertexPair=>{
      val vertex = vertexPair._1
      val index = vertexPair._2
      var crr = toNeighbourList(vertexArray, vertex)
      crr = crr.updated(index, 1f)
      crr
    })
  }

  def getUASScore(): Double = scoreUAS

  def getLASScore(): Double = scoreLAS


  def toLabeledVertices():Array[LabeledVertex]={
    destinationMap.toArray.flatMap {case(vertex, array)=>{
      array.map(edgeOperation=> {
        edgeOperation.getDestinationLabeledVertex()
      })
    }}
  }

  def computeLASScore(): Double = {
    destinationMap.toArray.map { case (_, ops) => {
      ops.map(edgeOperation => edgeOperation.getScore())
        .sum / ops.length
    }
    }.sum / destinationMap.size
  }

  def setEdge(edge: Edge): this.type = {
    destinationMap(edge.getDestinationVertex()).foreach(targetOperation => {
      if (targetOperation.getKey().equals(edge.getKey())) targetOperation.setEdge(edge)
    })

    this
  }

  def getVertex(id: Int): Vertex = {
    val vertex = vertices.find(v => v.id == id)
    if (vertex.isDefined) vertex.get
    else new Vertex(0, 0)
  }

  def copy(): EdgeGraph = {
    new EdgeGraph(vertices, sourceMap, destinationMap)
  }

  def contains(vertex: Vertex): Boolean = {
    vertices.contains(vertex)
  }

  def containDestination(vertex: Vertex): Boolean = {
    destinationMap.contains(vertex)
  }

  def filterShift(): this.type = {
    sourceMap = sourceMap.mapValues(array => array.filter(op => !op.isShift())).toMap
    destinationMap = destinationMap.mapValues(array => array.filter(op => !op.isShift())).toMap
    this
  }

  def getNeighbors(vertex: Vertex): Array[LabeledVertex] =
    if (sourceMap.contains(vertex)) {
      val neighbours = sourceMap(vertex).map(edgeOperation => edgeOperation.getDestinationLabeledVertex())
      neighbours
    }
    else {
      Array[LabeledVertex]()
    }

  def toUAS(): Map[Int, Int] = {
    destinationMap.toArray.flatMap { case (_, links) => {
      (links.map(edgeOperation => edgeOperation.getDestinationVertex().id -> edgeOperation.getSourceVertex().id))
    }
    }.toMap
  }

  def toLAS(): Map[(Int, Int), Int] = {
    destinationMap.toArray.flatMap { case (_, links) => {
      (links.map(edgeOperation => (edgeOperation.getSourceVertex().id, edgeOperation.getDestinationVertex().id) -> edgeOperation.getEdge().getLabel()))
    }
    }.toMap
  }
}


