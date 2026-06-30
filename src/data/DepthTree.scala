package data

import scala.collection.mutable

class DepthTree(var operation: Operation, var index: Int = 0) {

  def copy(): DepthTree = {
    new DepthTree(operation.copy(), index)
  }

  def expand(sentence: Sentence): Array[DepthTree] = {

    var array = Array[DepthTree]()


    if (operation.stack.length > 1) {
      //LEFT
      var simulate = mutable.Stack(operation.stack: _*)
      if (operation.doLeft()) {
        val po1 = simulate.pop()
        val po2 = simulate.pop()

        simulate.push(po1)
        val leftOperation = new Operation("LEFT", null, Seq(po1, po2))
        leftOperation.setStack(simulate.toArray)
        leftOperation.setSentence(sentence)
        array :+= new DepthTree(leftOperation, index)
      }

      //RIGHT
      if (operation.doRight()) {
        simulate = mutable.Stack(operation.stack: _*)
        val po1 = simulate.pop()
        val po2 = simulate.pop()
        simulate.push(po2)
        val rightOperation = new Operation("RIGHT", null, Seq(po2, po1))
        rightOperation.setStack(simulate.toArray)
        rightOperation.setSentence(sentence)
        array :+= new DepthTree(rightOperation, index)
      }
    }

    if (index < sentence.size()) {
      val po1 = sentence.word(index)
      val simulate = mutable.Stack(operation.stack: _*)
      simulate.push(po1)
      val newOperation = new Operation("SHIFT", null, Seq(po1, po1))
      newOperation.setStack(simulate.toArray)
      newOperation.setSentence(sentence)
      array :+= new DepthTree(newOperation, index + 1)
    }


    array

  }

}
