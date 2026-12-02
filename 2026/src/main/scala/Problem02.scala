import scala.annotation.nowarn
import scala.io.Source

@main def problem02(): Unit =
  //val file = "02-test.txt"
  val file = "02-input.txt"
  val input = Source.fromResource(file).getLines().toVector.head.toVector

  val pattern = "roygbv".toVector
  def distance(from: Char, to: Char): Int =
    if from == to then pattern.length else
      val fromIndex = pattern.indexOf(from)
      val toIndex = pattern.indexOf(to)
      (toIndex + pattern.length - fromIndex) % pattern.length

  @nowarn("msg=not.*?exhaustive")
  def totalDistance(sequence: Vector[Char]): Long =
    sequence.prepended('r').sliding(2).map {
      case Vector(from, to) => distance(from, to).toLong
    }.sum

  val result1 = totalDistance(input)
  println(result1)

  val target = "rvbgyo".toVector
  val result2 = totalDistance(input.sortBy(target.indexOf))
  println(result2)
