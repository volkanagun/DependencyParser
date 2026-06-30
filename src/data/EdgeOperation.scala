package data

class EdgeOperation(var edge: Edge, var operation: String) extends Ordered[EdgeOperation] {
  override def compare(that: EdgeOperation): Int = edge.compare(that.edge)

  override def hashCode(): Int = edge.hashCode() * 7 + operation.hashCode()


  def copy(): EdgeOperation = {
    new EdgeOperation(edge.copy(), operation)
  }

  def getEdge(): Edge = {
    edge
  }

  def getKey(): Key = {
    edge.getKey()
  }

  def setEdge(edge: Edge): this.type = {
    this.edge = edge
    this
  }

  def getSource(): Int = {
    edge.key.source
  }

  def getSourceVertex(): Vertex = {
    new Vertex(edge.key.source,edge.key.srcIndex, edge.key.srcFeatures, 1.0)
  }

  def getDestination(): Int = {
    edge.key.destination
  }

  def getDestinationVertex(): Vertex = {
    new Vertex(edge.key.destination,edge.key.dstIndex, edge.key.dstFeatures, 1.0)
  }

  def getDestinationLabeledVertex(): LabeledVertex = {
    new LabeledVertex(edge.key.destination, edge.key.dstIndex, edge.score.label, edge.key.dstFeatures, 1.0)
  }

  def getScore(): Double = {
    edge.getScore()
  }

  def isShift(): Boolean = {
    "SHIFT".equals(operation)
  }

  override def toString = s"EdgeOperation($edge)"

  private def canEqual(other: Any): Boolean = other.isInstanceOf[EdgeOperation]


}
