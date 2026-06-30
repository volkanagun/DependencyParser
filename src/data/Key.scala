package data


class Key(val source: Int, val destination: Int) extends Ordered[Key] {


  var srcIndex:Int = 0
  var dstIndex:Int = 0

  var srcLemma: Int = 0
  var srcPOS: Int = 0
  var dstLemma: Int = 0
  var dstPOS: Int = 0


  var srcFeatures: Array[Int] = Array()
  var dstFeatures: Array[Int] = Array()


  def setSrcLemma(id: Int): this.type = {
    this.srcLemma = id
    this
  }

  def setSrcIndex(index: Int): this.type = {
    this.srcIndex = index
    this
  }

  def setSrcPOS(id: Int): this.type = {
    this.srcPOS = id
    this
  }

  def setSrcFeatures(id: Array[Int]): this.type = {
    this.srcFeatures = id
    this
  }

  def setDstLemma(id: Int): this.type = {
    this.dstLemma = id
    this
  }

  def setDstIndex(index: Int): this.type = {
    this.dstIndex = index
    this
  }

  def setDstPOS(id: Int): this.type = {
    this.dstPOS = id
    this
  }

  def setDstFeatures(id: Array[Int]): this.type = {
    this.dstFeatures = id
    this
  }

  def featurePairs(): Array[Key] = {
    srcFeatures.flatMap(src => dstFeatures.map(dst => new Key(src, dst)))
  }

  def featureWordPair(): Array[Key] = {
    srcFeatures.map(src => new Key(src, destination))
  }

  def featureLemmaPair(): Array[Key] = {
    srcFeatures.map(src => new Key(src, dstLemma))
  }

  def featurePOSPair(): Array[Key] = {
    srcFeatures.map(src => new Key(src, dstPOS))
  }

  def lemmaPair(): Key = {
    new Key(srcLemma, dstLemma)
  }

  def lemmaWordPair(): Key = {
    new Key(srcLemma, destination)
  }

  def lemmaPOSPair(): Key = {
    new Key(srcLemma, dstPOS)
  }

  def lemmaFeaturePair(): Array[Key] = {
    dstFeatures.map(dst => new Key(srcLemma, dst))
  }

  def posPair(): Key = {
    new Key(srcPOS, dstPOS)
  }

  def posWordPair(): Key = {
    new Key(srcPOS, destination)
  }

  def posLemmaPair(): Key = {
    new Key(srcPOS, dstLemma)
  }

  def posFeaturePair(): Array[Key] = {
    dstFeatures.map(dst => new Key(srcPOS, dst))
  }

  def wordPair(): Key = {
    new Key(source, destination)
  }

  def wordPOSPair(): Key = {
    new Key(source, dstPOS)
  }

  def wordLemmaPair(): Key = {
    new Key(source, dstLemma)
  }

  def wordFeaturePair(): Array[Key] = {
    dstFeatures.map(dst => new Key(source, dst))
  }

  override def hashCode(): Int = source * 7 + destination

  override def equals(obj: Any): Boolean = {
    val other = obj.asInstanceOf[Key]
    other.source.equals(source) && other.destination.equals(destination)
  }


  override def compare(that: Key): Int = {
    if (source > that.source) 1
    else if (source < that.source) -1
    else if (source == that.source && destination > that.destination) 1
    else if (source == that.source && destination < that.destination) -1
    else 0
  }

  override def toString = s"Key($source, $destination)"
}