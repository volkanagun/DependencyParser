package relations

import scala.collection.mutable
import scala.util.Random

class EmbeddingsDB(val embeddingSize: Int = 32,
                   val learningRate: Double = 0.01,
                   val margin: Double = 1.0) {

  private val random = new Random(13L)
  private val predicateContexts = mutable.Map[String, mutable.Map[String, Double]]()
  private val argumentContexts = mutable.Map[String, mutable.Map[String, Double]]()
  private val entityEmbeddings = mutable.Map[String, Array[Double]]()
  private val relationEmbeddings = mutable.Map[String, Array[Double]]()
  private val relationProjections = mutable.Map[String, Array[Double]]()

  def train(relations: Seq[ExtractedRelation]): this.type = {
    relations.foreach(update)
    this
  }

  def update(relation: ExtractedRelation): Unit = {
    val predicateKey = relation.kind + ":" + relation.predicate
    relation.arguments.foreach(arg => {
      val argumentKey = arg.role + ":" + arg.word.lemma
      increment(predicateContexts, predicateKey, argumentKey, relation.confidence)
      increment(argumentContexts, argumentKey, predicateKey, relation.confidence)
      trainTriple(predicateKey, relationKey(arg.role), argumentKey, relation.confidence)
    })
  }

  def score(predicate: String, arguments: Seq[PredicateArgument]): Double = {
    if (arguments.isEmpty) 0d
    else arguments.map(arg => predicateCompatibility(predicate, arg.word.lemma, arg.role)).sum / arguments.size
  }

  def predicateCompatibility(predicate: String, argumentLemma: String, role: String): Double = {
    val argumentKey = role + ":" + argumentLemma
    val relation = relationKey(role)
    val positiveEnergy = tripleEnergy(predicate, relation, argumentKey)
    1d / (1d + positiveEnergy)
  }

  def transRLoss(predicate: String, argumentLemma: String, role: String): Double = {
    val argumentKey = role + ":" + argumentLemma
    val relation = relationKey(role)
    val positiveEnergy = tripleEnergy(predicate, relation, argumentKey)
    val negativeEnergy = tripleEnergy(predicate, relation, role + ":__unknown__")
    math.max(0d, margin + positiveEnergy - negativeEnergy)
  }

  private def relationKey(role: String): String =
    "rel:" + role

  private def trainTriple(head: String, relation: String, tail: String, confidence: Double): Unit = {
    val headVec = entity(head)
    val tailVec = entity(tail)
    val relationVec = relationEmbedding(relation)
    val projection = projectionVector(relation)

    val projectedHead = project(headVec, projection)
    val projectedTail = project(tailVec, projection)
    val diff = Array.tabulate(embeddingSize)(i => projectedHead(i) + relationVec(i) - projectedTail(i))
    val scale = learningRate * confidence

    for (i <- 0 until embeddingSize) {
      val gradient = diff(i)
      headVec(i) -= scale * gradient * projection(i)
      relationVec(i) -= scale * gradient
      tailVec(i) += scale * gradient * projection(i)
      projection(i) -= scale * gradient * (headVec(i) - tailVec(i))
    }

    normalize(headVec)
    normalize(tailVec)
    normalize(relationVec)
    normalizeProjection(projection)
  }

  private def tripleEnergy(head: String, relation: String, tail: String): Double = {
    val headVec = entity(head)
    val tailVec = entity(tail)
    val relationVec = relationEmbedding(relation)
    val projection = projectionVector(relation)
    val projectedHead = project(headVec, projection)
    val projectedTail = project(tailVec, projection)
    math.sqrt(Array.tabulate(embeddingSize)(i => {
      val value = projectedHead(i) + relationVec(i) - projectedTail(i)
      value * value
    }).sum)
  }

  private def entity(key: String): Array[Double] =
    entityEmbeddings.getOrElseUpdate(key, randomVector())

  private def relationEmbedding(key: String): Array[Double] =
    relationEmbeddings.getOrElseUpdate(key, randomVector())

  private def projectionVector(key: String): Array[Double] =
    relationProjections.getOrElseUpdate(key, Array.fill(embeddingSize)(1.0))

  private def randomVector(): Array[Double] = {
    val vector = Array.fill(embeddingSize)(random.nextDouble() - 0.5)
    normalize(vector)
    vector
  }

  private def project(vector: Array[Double], projection: Array[Double]): Array[Double] =
    Array.tabulate(embeddingSize)(i => vector(i) * projection(i))

  private def normalize(vector: Array[Double]): Unit = {
    val norm = math.sqrt(vector.map(value => value * value).sum)
    if (norm > 0d) {
      for (i <- vector.indices) {
        vector(i) = vector(i) / norm
      }
    }
  }

  private def normalizeProjection(vector: Array[Double]): Unit = {
    for (i <- vector.indices) {
      vector(i) = math.max(0.1, math.min(2.0, vector(i)))
    }
  }

  private def increment(store: mutable.Map[String, mutable.Map[String, Double]],
                        key: String,
                        context: String,
                        value: Double): Unit = {
    val vector = store.getOrElseUpdate(key, mutable.Map[String, Double]())
    vector.update(context, vector.getOrElse(context, 0d) + value)
  }
}
