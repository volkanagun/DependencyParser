package data

class Sentence(var text: String = "") {

  var words = Seq[Word]()
  var map = Map[Word, Seq[WordLink]]()

  def size(): Int = words.size

  def add(source: Word, destination: Word, label: String): this.type = {
    map = map.updated(source, (map.getOrElse(source, Seq[WordLink]()) :+ new WordLink(source, destination, label)))
    this
  }

  def add(destination: Word, link: WordLink): this.type = {
    map = map.updated(destination, (map.getOrElse(destination, Seq[WordLink]()) :+ link))
    this
  }

  def add(source: Word): this.type = {
    words = words :+ source
    this
  }

  def index(word: Word): Int = {
    words.indexOf(word)
  }

  def word(index: Int): Word = {
    words(index)
  }

  def ngramLemma(ngram: Int): Seq[String] = {
    words.flatMap(word => word.ngramLemma(ngram))
  }

  def toSequence(): Seq[String] = {
    words.map(word => word.wordIndex())
  }


  def build(): this.type = {
    map.foreach { case (word, links) => {
      links.foreach(link => {
        if(link.sourceIndex >= words.length) {
          val debug = 0;
        }
        else if (link.sourceIndex >= 0) link.source = words(link.sourceIndex)

      })
    }
    }

    this
  }
}

class Word(var index: Int, var word: String, var lemma: String, var pos: String, var features: Array[String] = Array[String]()) extends Serializable {
  def ngram(length: Int): Seq[String] = {
    word.sliding(length, 1).toSeq
  }

  def ngramLemma(length: Int): Seq[String] = {
    lemma.sliding(length, 1).toSeq
  }

  def wordIndex(): String = {
    word + "_" + index
  }

  def isRoot(): Boolean = {
    index == -1
  }

  override def toString = s"Word($lemma)"


  private def canEqual(other: Any): Boolean = other.isInstanceOf[Word]

  override def equals(other: Any): Boolean = {
    other match {
      case that: Word =>
        that.canEqual(this) &&
          index == that.index &&
          word == that.word
      case _ => false
    }
  }

  override def hashCode(): Int = {
    val state = Seq(index, word)
    state.map(_.hashCode()).foldLeft(0)((a, b) => 31 * a + b)
  }
}

class WordLink(var source: Word, var destination: Word, var label: String)  {
  var sourceIndex = 0
  var destinationIndex = 0


  override def toString = s"WordLink($source, $destination)"
}

class Operation(var opType: String, var relType: String, var src2target: Seq[Word]) {

  var stack: Array[Word] = Array[Word]()
  var sentence: Sentence = null


  def copy(): Operation = {
    new Operation(opType, relType, src2target).setStack(stack)
      .setSentence(sentence)
  }

  def addStack(word: Word): this.type = {
    stack = stack :+ word
    this
  }

  def doLeft(): Boolean = {
    if (stack.length > 1) {
      !stack.take(2).last.isRoot()
    }
    else {
      true
    }
  }

  def doRight(): Boolean = {
    if (stack.length > 1) {
      !stack.head.isRoot()
    }
    else {
      true
    }
  }

  def doRoot(): Boolean = {
    if (stack.length == 1) {
      stack.head.isRoot()
    }
    else {
      true
    }
  }


  def setSentence(sentence: Sentence): this.type = {
    this.sentence = sentence
    this
  }

  def tuple(): (String, String, String) = {
    if (isShift()) (src2target.head.word, "none", "none")
    else if (isRight()) (src2target.head.word, relType, src2target.last.word)
    else if (isLeft()) (src2target.head.word, relType, src2target.last.word)
    else ("none", "none", "none")
  }

  def setStack(stack: Array[Word]): this.type = {
    this.stack = stack
    this
  }

  def setOperation(opType: String): this.type = {
    this.opType = opType
    this
  }

  def setRelation(relType: String): this.type = {
    this.relType = relType
    this
  }

  def equalByOpType(operation: Operation): Boolean = {
    this.opType.equals(operation.opType)
  }

  def equalByRelType(operation: Operation): Boolean = {
    this.relType.equals(operation.relType)
  }


  def inputs(ngrams: Int): Array[Array[String]] = {
    val word = src2target.head
    val stackTop1 = if (stack.size > 0) stack.head else Word("none")
    val stackTop2 = if (stack.size > 1) stack.tail.head else Word("none")

    val ii = sentence.index(word)

    val f0 = word.pos +: word.features
    val f1 = stackTop1.pos +: stackTop1.features
    val f2 = stackTop2.pos +: stackTop2.features

    val result = Array(
      Array(word.lemma),
      f0.distinct,
      Array(stackTop1.lemma),
      f1.distinct,
      Array(stackTop2.lemma),
      f2.distinct
    )

    result;
  }

  def outputs(): Seq[Seq[String]] = {
    Seq(Seq(opType), Seq(relType))
  }

  def outputsOp(): Array[Array[String]] = {
    Array(Array(opType))
  }

  def outputsRel(): Array[Array[String]] = {
    Array(Array(relType))
  }


  def isLeft() = "LEFT".equals(opType)

  def isRight() = "RIGHT".equals(opType)

  def isShift() = "SHIFT".equals(opType)

  private def canEqual(other: Any): Boolean = other.isInstanceOf[Operation]

  override def equals(other: Any): Boolean = {
    other match {
      case that: Operation =>
        that.canEqual(this) &&
          stack == that.stack &&
          opType == that.opType &&
          src2target == that.src2target
      case _ => false
    }
  }

  override def hashCode(): Int = {
    val state = Seq(stack, opType, src2target)
    state.map(_.hashCode()).foldLeft(0)((a, b) => 31 * a + b)
  }
}
object Word {
  def apply(): Word = {
    new Word(-1, "root", "root", "root", Array("root"))
  }

  def apply(item: String): Word = {
    new Word(-1, "NONE", "NONE", "NONE", Array("NONE"))
  }
}
