package data

class DependencyScore {


  
  /*def isLeft(sentence: Sentence, stack: mutable.Stack[Word], word: Word): Option[Operation] = {
    if stack.size <= 1 then
      None
    else
      val top1Word = stack.head
      val top2Word = stack.tail.head
      if !sentence.map.contains(top1Word) then None
      else {
        val links = sentence.map(top1Word)
        links.find(theLink => theLink.destination.equals(top2Word)) match {
          case Some(link) => {
            Some(new Operation("LEFT", link.label, Seq(word, top1Word, top2Word))
              .setSentence(sentence)
              .setStack(stack.toArray[Word]))
          }
          case None => None
        }
      }
    end if
  }

  def isRight(sentence: Sentence, stack: mutable.Stack[Word], word: Word): Option[Operation] = {
    if stack.size <= 1 then
      None
    else
      val top1Word = stack.head
      val top2Word = stack.tail.head
      if !sentence.map.contains(top2Word) then None
      else {
        val links = sentence.map(top2Word)
        links.find(theLink => theLink.destination.equals(top1Word)) match {
          case Some(link) => Some(new Operation("RIGHT", link.label, Seq(word, top2Word, top1Word))
            .setSentence(sentence)
            .setStack(stack.toArray[Word]))
          case None => None
        }
      }
    end if

  }

  def isShift(sentence: Sentence, stack: mutable.Stack[Word], word: Word): Operation = {
    new Operation("SHIFT", "none", Seq(word)).setSentence(sentence).setStack(stack.toArray[Word])
  }

  def pseudo(operation: Operation, stack: mutable.Stack[Word], sentence: Sentence, index: Int): Int = {
    if (operation.isLeft()) {
      val word1top = stack.pop()
      val word2top = stack.pop()
      stack.push(word1top)
      index
    }
    else if (operation.isRight()) {
      stack.pop()
      index
    }
    else {
      val word = operation
        .src2target
        .head
      stack.push(word)
      index + 1
    }
  }

  def convert(sentence: Sentence): Seq[Operation] = {
    val root = Word()
    val stack = mutable.Stack[Word](root)
    var operations = Seq[Operation]()
    val words = sentence.words
    var i = 0

    while (i < words.length) {
      val word = words(i)
      val leftOp = isLeft(sentence, stack, word)
      val rightOp = isRight(sentence, stack, word)
      if (leftOp.isDefined) {
        operations = operations :+ leftOp.get
        i = pseudo(leftOp.get, stack, sentence, i)
      }
      else if (rightOp.isDefined) {
        operations = operations :+ rightOp.get
        i = pseudo(rightOp.get, stack, sentence, i)
      }
      else {
        val shiftOp = isShift(sentence, stack, word)
        operations = operations :+ shiftOp
        i = pseudo(shiftOp, stack, sentence, i)
      }
    }
    operations
  }
  
  def readTreebank(filename: String): Array[Sentence] = {
    println("Filename: " + filename)
    var sentences = Array[Sentence]()
    var cnt = 0
    var sentence: Sentence = new Sentence("0")
    val locale = new Locale("tr")

    Source.fromFile(filename).getLines().foreach(line => {
      if (line.startsWith("# sent_id")) {
        val id = line.split("\\=").last.trim
        sentence = new Sentence(id)
      }
      else if (line.startsWith("# text")) {
        val value = line.split("\\=").last.trim
        sentence.text = value
      }
      else if (line.startsWith("#")) {
        //Skip
      }
      else if (line.trim.isEmpty) {
        cnt += 1
        sentences = sentences :+ sentence.build()
        sentence = Sentence(cnt.toString)

      }
      else {
        val split = line.split("\t")
        val id = split.head
        if (!id.contains("-")) {
          val index = id.toInt - 1
          val wordText = split(1).trim
          val wordLemma = split(1).trim.toLowerCase(locale)
          val pos = split(3).trim
          val destinationIndex = split(6).trim.toInt - 1
          val destinationWord = split(6).trim.toInt - 1
          val linkLabel = split(7).trim
          val features = split(5).split("\\|")

          val sourceWord = new Word(index, wordText, wordLemma, pos, features)
          val link = new WordLink(sourceWord, null, linkLabel)

          link.sourceIndex = index
          link.destinationIndex = destinationIndex

          sentence.add(sourceWord, link)
          sentence.add(sourceWord)

        }
      }
    })

    sentences
  }
*/
  
}
