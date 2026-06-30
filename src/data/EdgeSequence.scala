package data

class EdgeSequence(var array: Array[Edge]) {
  override def hashCode(): Int = array.sorted.foldRight[Int](7) { case (a, m) => m * 7 + a.hashCode() }

  override def equals(obj: Any): Boolean = {
    val other = obj.asInstanceOf[EdgeSequence]
    other.hashCode() == hashCode()
  }
}
