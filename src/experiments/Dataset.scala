package experiments

import data.{Operation, Sentence, Word, WordLink}
import models.FrequencyModel

import java.io.File
import java.util.Locale
import scala.collection.mutable
import scala.io.Source


class Dataset() {

  val locale = new Locale("tr")

  def processWord(word: String, start: Boolean): Array[String] = {
    val characters: Array[Char] = word.toCharArray()
    val headCharacter = characters(0)
    if (!start && Character.isLetter(headCharacter) && Character.isUpperCase(headCharacter) || word.contains("'")) Array("entity")
    else if (!start && Character.isLetter(headCharacter) && !Character.isUpperCase(headCharacter)) {
      val length = Math.min(word.length, 5)
      val stem = word.substring(0, length)
      val suffix = word.substring(length, word.length)
      Array(stem, suffix)
    }
    else if (Character.isDigit(headCharacter)) {
      Array("digit", "digit")
    }
    else {
      Array(word)
    }
  }

  def tokenize(sentence: String): Seq[String] = {
    sentence.split("\\s+").toSeq
  }

  def processSentence(text: String): Sentence = {
    val tokens = tokenize(text)
    val sentence = new Sentence(text)
    var start = true
    tokens.zipWithIndex.foreach { case (token, index) => {
      val crr = processWord(token, start)
      val woo = new Word(index, token, crr.head, "null", crr.tail)
      sentence.add(woo)
      start = false
    }
    }
    sentence
  }

  def readDependency(model: FrequencyModel, filename: String, maxSize: Int): Array[Sentence] = {
    scala.io.Source.fromFile(filename)
      .getLines()
      .take(maxSize)
      .toArray.map { text => processSentence(text)
      }.map(sentence => {
        sentence
      })
  }

  def readTreebanks(folder: String): Array[Sentence] = {
    val files = new File(folder).listFiles()
    files.map(f => readTreebank(f.getPath))
      .flatMap(sentences => sentences.toSeq)
  }

  def readTreebank(filename: String): Array[Sentence] = {
    var sentences = Array[Sentence]()
    var cnt = 0
    var sentence: Sentence = new Sentence("0")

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
        sentence = new Sentence(cnt.toString)

      }
      else {
        val split = line.split("\t")
        val id = split.head
        if (!id.contains("-") && !id.contains(".")) {

          try {
            val destinationIndex = Integer.parseInt(id) - 1
            val wordText = split(1).trim
            val wordLemma = split(1).trim.toLowerCase(locale)
            val pos = split(3).trim
            val sourceIndex = Integer.parseInt(split(6).trim) - 1
            val linkLabel = split(7).trim
            val features = split(5).split("\\|")
            val destinationWord = new Word(destinationIndex, wordText, wordLemma, pos, features)
            if (linkLabel.equals("root")) {
              val sourceWord = new Word(sourceIndex, "root", "root", "root", Array())
              val link = new WordLink(sourceWord, destinationWord, linkLabel)
              link.sourceIndex = sourceIndex
              link.destinationIndex = destinationIndex
              sentence.add(destinationWord, link)
            }
            else {
              val link = new WordLink(null, destinationWord, linkLabel)
              link.sourceIndex = sourceIndex
              link.destinationIndex = destinationIndex
              sentence.add(destinationWord, link)
            }

            sentence.add(destinationWord)
          }
          catch {
            case _: Exception => {
              val debug = 0
            }
          }
        }
      }
    })

    sentences
  }

  def pseudo(operation: Operation, stack: mutable.Stack[Word], sentence: Sentence, index: Int): Int =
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

  def isLeft(sentence: Sentence, stack: mutable.Stack[Word], word: Word): Option[Operation] = {
    if (stack.size <= 1) {
      None
    } else {
      val top1Word = stack.head
      val top2Word = stack.tail.head
      if (!sentence.map.contains(top1Word)) None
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
    }
  }

  def isRight(sentence: Sentence, stack: mutable.Stack[Word], word: Word): Option[Operation] = {
    if (stack.size <= 1) {
      None
    } else {
      val top1Word = stack.head
      val top2Word = stack.tail.head
      if (!sentence.map.contains(top2Word)) None
      else {
        val links = sentence.map(top2Word)
        links.find(theLink => theLink.destination.equals(top1Word)) match {
          case Some(link) => Some(new Operation("RIGHT", link.label, Seq(word, top2Word, top1Word))
            .setSentence(sentence)
            .setStack(stack.toArray[Word]))
          case None => None
        }
      }
    }

  }

  def isShift(sentence: Sentence, stack: mutable.Stack[Word], word: Word): Operation = {
    new Operation("SHIFT", "none", Seq(word)).setSentence(sentence).setStack(stack.toArray[Word])
  }

}