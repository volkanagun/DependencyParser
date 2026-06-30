package data

import models.FrequencyModel

import scala.collection.parallel.CollectionConverters.ImmutableIterableIsParallelizable

class DependencyParse(val model: FrequencyModel, val sentence: Sentence, val maxDepth: Int = 3,
                      val topEdges: Int = 5, val topGraphs: Int = 2) {


  //var found = Array[EdgeOperation]()
  val root = rootTree(model)

  def isSpanning(vertices: Set[Vertex],
                 sourceMap: Map[Vertex, Array[EdgeOperation]],
                 destinationMap: Map[Vertex, Array[EdgeOperation]],
                 edgeOperation: EdgeOperation): Boolean = {


    if (edgeOperation.isShift()) true
    else if (!destinationMap.contains(edgeOperation.getDestinationVertex())) {
      val newMap = sourceMap + (edgeOperation.getSourceVertex() -> Array(edgeOperation))
      val start = edgeOperation.getSourceVertex()
      val notfound = !hasCycle(start, Set(), newMap)
      notfound
    }
    else {
      val nospanning = false
      nospanning
    }
  }

  def hasCycle(start: Vertex, set: Set[Vertex], sourceMap: Map[Vertex, Array[EdgeOperation]]): Boolean = {
    //path
    if (set.contains(start)) {
      true
    }
    else if (!sourceMap.contains(start)) {
      false
    }
    else {
      val newSet = set + start
      val items = sourceMap(start)
      items.exists(item => hasCycle(item.getDestinationVertex(), newSet, sourceMap))
    }
  }

  def rootTree(model: FrequencyModel): EdgeTree = {
    val word = Word()
    val id = model.retrieveWord(word.lemma)
    val key = new Key(id, id)
    val rootEdgeOperation = new EdgeOperation(new Edge(key, 0d), "root")
    val operation = new Operation("root", "none", Seq()).addStack(word)

    val rootDepthTree = new DepthTree(operation)
    val edgeTree = new EdgeTree(rootEdgeOperation, rootDepthTree)
    val edgeGraph = new EdgeGraph(new Vertex(key.source,key.srcIndex, Array(), 1d))
    edgeTree.setGraph(edgeGraph)
  }


  def parse(): this.type = {
    agenda(root)
    this
  }

  def parseGraph(): Option[EdgeGraph] = {
    agenda(root)
    exportGraph()
  }

  def parseBeam(): Option[EdgeGraph] = {
    agendaBeam(root)
    exportGraph()
  }

  def parseTopGraph(top: Int = 100): Array[EdgeGraph] = {
    agenda(root)
    exportGraph(top)
  }

  def parseBeamTopGraph(top: Int = 100): Array[EdgeGraph] = {
    agendaBeam(root)
    exportGraph(top)
  }

  def parseBeamPairs(top: Int = 100): Array[(Array[EdgeTree], EdgeGraph)] = {
    agendaBeam(root)
    exportPairs(top)
  }

  def updateLASGraph(childGraph: EdgeGraph, edgeTree: EdgeTree): Array[EdgeGraph] = {
    model.suggest(edgeTree, topEdges).map(edge => {
      childGraph.copy().setEdge(edge)
    })
  }

  def updateLASGraph(childGraphs: Array[EdgeGraph], edgeTree: EdgeTree): Array[EdgeGraph] = {
    childGraphs.flatMap(childGraph => updateLASGraph(childGraph, edgeTree))
  }

  def updateLASGraph(childTree: EdgeTree): Array[EdgeGraph] = {
    val childGraph = childTree.getGraph()
    val edges = childGraph.vertices.filter(v => childGraph.destinationMap.contains(v))
      .flatMap(v => childGraph.destinationMap(v))
    var graphs = Array[EdgeGraph](childGraph)
    edges.foreach(edgeOperation => {
      graphs = updateLASGraph(graphs, new EdgeTree(edgeOperation, childTree.getDepthTree()))
    })
    graphs
  }

  def updateUASGraph(parentTree: EdgeTree, newTree: EdgeTree, newEdge: Edge): EdgeTree = {

    if (!newTree.edgeOperation.isShift()) {

      parentTree.addChild(newTree)
      newTree.setParent(parentTree)

      val vertices = parentTree.getVertices()
      val sourceMap = parentTree.getSourceMap()
      val destinationMap = parentTree.getDestinationMap()

      val sourceVertex = newTree.getSourceVertex()
      val destinationVertex = newTree.getDestinationVertex()

      val newVertices = vertices + newTree.getSourceVertex() + newTree.getDestinationVertex()
      val newSourceMap = sourceMap.updated(sourceVertex, sourceMap.getOrElse(sourceVertex, Array[EdgeOperation]()) :+ newTree.edgeOperation)
      val newDestinationMap = destinationMap + (destinationVertex -> Array(newTree.edgeOperation))
      val newEdgeGraph = new EdgeGraph(newVertices, newSourceMap, newDestinationMap)
      val graphScore = parentTree.getUASScore() + newEdge.getScore()

      newEdgeGraph.setUASScore(graphScore)
      newTree.setGraph(newEdgeGraph)

    }
    else {
      parentTree.addChild(newTree)
      newTree.setParent(parentTree)
      newTree.setGraph(parentTree.getGraph())
    }

  }

  def agendaBeam(parentTree: EdgeTree, depth: Int): Array[EdgeTree] = {
    if (depth < maxDepth) {
      val expandedEdges = expandEdges(parentTree)
      val allEdges = expandedEdges.filter(candidate => {
          isSpanning(parentTree.getVertices(), parentTree.getSourceMap(),
            parentTree.getDestinationMap(),
            candidate.edgeOperation)
        }).map(edgeTree=> updateUASGraph(parentTree, edgeTree, edgeTree.getEdge()))
        .map(edgeTree => {
          (edgeTree, model.score(edgeTree, topEdges))
        }).filter(pair => pair._2.isDefined)
        .flatMap {case(newTree, _) => {
          agendaBeam(newTree, depth + 1)
        }}

      allEdges
    }
    else {
      Array(parentTree)
    }
  }

  def getParent(childNode: EdgeTree, crr: Int): EdgeTree = {
    if (crr < (maxDepth - 1) && childNode.hasParent()) getParent(childNode.getParent(), crr + 1)
    else childNode
  }

  /*def agendaBeam(parentNode: EdgeTree): EdgeTree = {
    val childTrees = agendaBeam(parentNode, 0).sortBy(edgeTree => edgeTree.getUASScore())
      .reverse

    val candidateParents = childTrees.map(childTree => getParent(childTree, 0))
      .groupBy(parentTree => parentTree.getKey())

    val candidateConnections = candidateParents.map(pair => (pair._1, pair._2.length)).toArray
      .sortBy(_._2).reverse
      .flatMap(pair => candidateParents(pair._1))


    val childConnections = candidateConnections.map(childTree => {
      agendaBeam(childTree)
    })

    val validConnections = childConnections.filter(edgeTree => containsAll(edgeTree.getGraph()))
      .sortBy(edgeTree => edgeTree.getGraph().getUASScore()).reverse.take(topGraphs)

    validConnections.
      flatMap(childTree => updateLASGraph(childTree.getGraph()).map(graph => childTree.copy()
        .setGraph(graph))).foreach(childTree => {

        parentNode.addChild(childTree)
        childTree.setParent(parentNode)
      })

    parentNode

  }*/
  def agendaBeam(parentNode: EdgeTree): EdgeTree = {
    val childTrees = agendaBeam(parentNode, 0).sortBy(edgeTree => edgeTree.getUASScore())
      .reverse

    /*val map = childTrees.groupBy(edgeTree => edgeTree.getKey())
    val candidateConnections = childTrees.map(edgeTree => (getParent(edgeTree, 0), edgeTree.getKey()))
      .groupBy { case (parentTree, key) => parentTree.getKey() }
      .toArray.map(pair => (pair._2.map(_._2), pair._2.length))
      .sortBy(_._2).reverse.flatMap(pair => pair._1)
      .flatMap(key => map(key))*/

    val childConnections = childTrees.map(childTree => {
      agendaBeam(childTree)
    })

    val validConnections = childConnections.filter(edgeTree => containsAll(edgeTree.getGraph()))
      .sortBy(edgeTree => edgeTree.getGraph().getUASScore()).reverse

    validConnections.
      flatMap(childTree => updateLASGraph(childTree).map(graph => childTree.copy()
        .setGraph(graph))).foreach(childTree => {
        parentNode.addChild(childTree)
        childTree.setParent(parentNode)
      })

    parentNode

  }


  def agenda(parentNode: EdgeTree): Option[EdgeTree] = {

    val edgeGraph = parentNode.edgeGraph
    val vertices: Set[Vertex] = edgeGraph.vertices
    val sourceMap: Map[Vertex, Array[EdgeOperation]] = edgeGraph.sourceMap
    val destinationMap: Map[Vertex, Array[EdgeOperation]] = edgeGraph.destinationMap

    //Candidate valid operations
    val expandedEdges = expandEdges(parentNode)
    val candidateConnections = expandedEdges.filter(candidate => {
      isSpanning(vertices, sourceMap, destinationMap, candidate.edgeOperation)
    })

    val candidates = candidateConnections
      .map(edgeTree => {
        (edgeTree, model.suggest(edgeTree, topEdges))
      })
      .flatMap { case (edgeTree, edges) => {
        edges.map(edge => {
          edgeTree.copy().setEdge(edge)
        })
      }
      }.sortBy(edgeTree => edgeTree.getOperationScore()).reverse

    candidates.toList.par.map(edgeTree => {
        val sourceVertex = edgeTree.getSourceVertex()
        val destinationVertex = edgeTree.getDestinationVertex()

        if (!edgeTree.edgeOperation.isShift()) {
          val newVertices = vertices + edgeTree.getSourceVertex() + edgeTree.getDestinationVertex()
          val newEdge = edgeTree.edgeOperation.edge
          val newSourceMap = sourceMap.updated(sourceVertex, sourceMap.getOrElse(sourceVertex, Array[EdgeOperation]()) :+ edgeTree.edgeOperation)
          val newDestinationMap = destinationMap + (destinationVertex -> Array(edgeTree.edgeOperation))
          val newEdgeGraph = new EdgeGraph(newVertices, newSourceMap, newDestinationMap)
          val graphScore = parentNode.getUASScore() + newEdge.getScore() //model.score(newEdgeGraph, newEdge)
          newEdgeGraph.setUASScore(graphScore)
          edgeTree.setGraph(newEdgeGraph)
        }
        else {
          edgeTree.setGraph(edgeGraph.copy())
        }
      }).toArray
      .sortBy(edgeTree => edgeTree.getUASScore())
      .reverse
      .take(topGraphs)
      .map(childTree => agenda(childTree))
      .filter(childTree => childTree.isDefined)
      .foreach(childTree => {
        parentNode.addChild(childTree.get)
      })


    Some(parentNode)
  }


  def expandEdges(parentTree: EdgeTree): Array[EdgeTree] = {
    val depthTrees = parentTree.depthTree.expand(sentence)
    depthTrees.flatMap(depthTree => {
      val operation = depthTree.operation
      val Seq(src, dst) = operation.src2target
      val srcID = model.updateWord(src.word)
      val dstID = model.updateWord(dst.word)
      if (!operation.isShift()) {
        val srcFeatures = model.retrieveFeature(src.features)
        val dstFeatures = model.retrieveFeature(dst.features)
        val srcPos = model.retrievePOS(src.pos)
        val dstPos = model.retrievePOS(dst.pos)
        val srcLemma = model.retrieveLemma(src.lemma)
        val dstLemma = model.retrieveLemma(dst.lemma)

        val srcIndex = src.index
        val dstIndex = dst.index

        val key = new Key(srcID, dstID)
          .setSrcLemma(srcLemma)
          .setSrcIndex(srcIndex)
          .setSrcPOS(srcPos)
          .setSrcFeatures(srcFeatures)
          .setDstLemma(dstLemma)
          .setDstIndex(dstIndex)
          .setDstPOS(dstPos)
          .setDstFeatures(dstFeatures)

        val edge = new Edge(key, new Score(0))
        val edgeTree = new EdgeTree(new EdgeOperation(edge, operation.opType), depthTree)

        Some(edgeTree)
      }
      else {
        Some(new EdgeTree(new EdgeOperation(new Edge(srcID, dstID, model.retrieveLabel("none")), operation.opType), depthTree)
          .setGraph(parentTree.edgeGraph))
      }
    })
  }

  def retrievePaths(): Array[Array[EdgeTree]] = {
    val paths = Array[Array[EdgeTree]](Array())
    val finalPaths = retrievePaths(paths, root)
    finalPaths
  }

  def retrieveGraphs(): Array[Array[(EdgeGraph, Edge)]] = {
    val paths = retrievePaths()
    paths.map(parse => parse.map(edgeTree => (edgeTree.edgeGraph, edgeTree.edgeOperation.edge)))
  }

  def retrievePaths(array: Array[Array[EdgeTree]], edgeTree: EdgeTree): Array[Array[EdgeTree]] = {
    val children = edgeTree.children.toArray
    if (edgeTree.edgeOperation.isShift()) {
      if (children.isEmpty) array
      else {
        children.flatMap(child => retrievePaths(array, child))
      }
    }
    else {
      val farray = array.map(subarray => {
        subarray :+ edgeTree
      })
      if (children.isEmpty) farray
      else {
        children.flatMap(child => retrievePaths(farray, child))
      }

    }
  }

  def containsAll(edgeGraph: EdgeGraph): Boolean = {
    sentence.words.map(word => (model.retrieveWord(word.word), word.index)).forall{case(id, index) => {
      edgeGraph.containDestination(new Vertex(id, index))
    }}
  }

  def noSelf(edgeGraph: EdgeGraph): Boolean = {
    !edgeGraph.sourceMap.exists { case (sourceVertex, edges) => edges.exists(edgeOperation => edgeOperation.getDestinationVertex().equals(sourceVertex)) }
  }

  def exportGraph(): Option[EdgeGraph] = {
    val list = retrievePaths()
      .filter(path => !path.isEmpty)
      .map(paths => {
        val lastGraph = paths.last.edgeGraph
        lastGraph
      }).filter(edgeGraph => containsAll(edgeGraph))

    if (!list.isEmpty) Some(list.maxBy(item => item.computeLASScore()))
    else None
  }

  def exportGraph(top: Int): Array[EdgeGraph] = {
    val list = retrievePaths()
      //Path that has all shift operation
      .filter(path => !path.isEmpty)
      .map(paths => {
        val lastGraph = paths.last.edgeGraph
        lastGraph
      })

    val foundGraphs = list.sortBy(item => item.computeLASScore())
      .reverse
      .take(top)

    foundGraphs
  }

  def exportPairs(top: Int): Array[(Array[EdgeTree], EdgeGraph)] = {
    val list = retrievePaths()
      //Path that has all shift operation
      .filter(path => !path.isEmpty)
      .map(paths => {
        (paths, paths.last.edgeGraph)
      })

    val foundGraphs = list.sortBy(pair => pair._2.computeLASScore())
      .reverse
      .take(top)

    foundGraphs
  }

}
