package data

class Score(val label: Int, var count: Int, var weight: Double = 0d) {


  def this(label: Int) = this(label, 1, 1d)

  def copy(): Score = {
    new Score(label, count, weight)
  }

  def inc(): this.type = {
    count += 1
    this
  }

  def incBy(inc: Int): this.type = {
    count += inc
    this
  }

  def addWeight(inc: Double, by: Double): this.type = {
    weight = weight + by * inc
    this
  }

  def normalize(total: Double): this.type = {
    weight = count.toDouble / total
    this
  }

  override def hashCode(): Int = label.hashCode()

  override def equals(obj: Any): Boolean = {
    obj.asInstanceOf[Score].label.equals(label)
  }


  override def toString = s"Score($weight)"
}
