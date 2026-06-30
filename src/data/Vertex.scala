package data

class Vertex(val id: Int, val index:Int, val features: Array[Int], val score: Double) extends Serializable{
  //put incoming label here.

  def this(id: Int, index:Int) = this(id, index, Array(), 0d)

  override def hashCode(): Int = id

  override def equals(obj: Any): Boolean = {
    val other = obj.asInstanceOf[Vertex]
    other.id == id
  }

  override def toString = s"Vertex($id)"
}
