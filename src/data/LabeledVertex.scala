package data


class LabeledVertex(override val id: Int, override val index: Int, val labelID:Int, features: Array[Int], score: Double) extends Vertex(id,index, features, score){

  private def canEqual(other: Any): Boolean = other.isInstanceOf[LabeledVertex]

  override def equals(other: Any): Boolean = other match {
    case that: LabeledVertex =>
      super.equals(that) &&
        that.canEqual(this) &&
        id == that.id &&
        labelID == that.labelID
    case _ => false
  }

  override def hashCode(): Int = {
    val state = Seq(super.hashCode(), id, labelID)
    state.map(_.hashCode()).foldLeft(0)((a, b) => 31 * a + b)
  }
}
