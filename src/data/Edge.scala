package data


class Edge(val key: Key, val score: Score) extends Ordered[Edge] {


  def this(key: Key, value: Double) = this(key, new Score(0, 1, 1d))

  def this(src: Int, dst: Int, label: Int) = this(new Key(src, dst), new Score(label))

  def getKey(): Key = {
    key
  }

  def getSourceVertex(): Vertex = {
    new Vertex(key.source, key.srcIndex)
  }

  def getDestinationVertex(): Vertex = {
    new Vertex(key.destination, key.dstIndex)
  }

  def copy(): Edge = {
    new Edge(key, score.copy())
  }

  override def compare(that: Edge): Int = key.compare(that.key)

  override def hashCode(): Int = key.hashCode() * 7 + score.hashCode()


  def getScore(): Double = score.weight

  def getLabel(): Int = score.label

  override def toString = s"Edge($key)"
}