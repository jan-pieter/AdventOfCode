import scala.io.Source

@main def problem01(): Unit =
  //val file = "01-test.txt"
  val file = "01-input.txt"
  val input = Source.fromResource(file).getLines().toVector.map(_.toLong)

  val histogram = input.groupBy(identity).view.mapValues(_.size).toVector
  val mostCommon = histogram.sortBy(_._2).reverse.take(3)
  val result1 = mostCommon.map(_._1).product

  println(result1)

  val leastCommon = histogram.sortBy(_._2).take(3)
  val result2 = leastCommon.map(_._1).product

  println(result2)