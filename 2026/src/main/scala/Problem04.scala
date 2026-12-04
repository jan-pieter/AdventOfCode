import scala.io.Source

@main def problem04(): Unit =
  //val file = "04-test.txt"
  val file = "04-input.txt"
  val input = Source.fromResource(file).getLines().toVector.map(_.toVector)

  def isValidInstruction(barcode: Vector[Char], instruction: Vector[Char]): Boolean =
    barcode.zip(Vector.fill(barcode.length)(instruction).flatten.take(barcode.length)).forall {
      case ('?', _) => true
      case (b, i) => b == i
    }

  def shortestInstructions(barcode: Vector[Char]): Int = {
    barcode.indices.find{ i =>
      print('.')
      val pattern = barcode.take(i+1)
      val allowedChars = pattern.zipWithIndex.map {
        case ('?', j) => barcode.indices.filter(_ % pattern.length == j).map(barcode(_)).filter(_ != '?').toSet
        case (other, _) => Set(other)
      }
      allowedChars.forall(_.size <= 1) && isValidInstruction(barcode, allowedChars.map(_.headOption.getOrElse('r')))
    }.map(_+1).get
  }

  val result = input.map(shortestInstructions).sum
  println(result)

  val result2 = shortestInstructions(input.fold(Vector.empty[Char])(_ ++ _))
  println(result2)
