import scala.io.Source

object Day02 extends App{
  private def input() = Source.fromResource("test/day02.txt").getLines()

  def partOne() = {
    val program = input().next()
    val path = "roygbvroygbvroygbvroygbvroygbvroygbvroygbvroygbv"

    var position = 0
    val dist = program.map(
      instruction => {
        //println(s"Position ${position}")
        val right = path.drop(position+1)
        val destinationToRight = right.zipWithIndex.find { case (char, _) => char == instruction }.map(_._2)
        if (destinationToRight.isDefined) {
          position = position + destinationToRight.get + 1
          //println(s"A: ${destinationToRight.get + 1}")
          destinationToRight.get + 1
        } else {
          //println("Passing start")
          val destTotal = path.zipWithIndex.find { case (char, _) => char == instruction }.map(_._2).get
          position = (position + destTotal + 1 + right.length)% path.length
         // println(s"A: ${destTotal + 1 + right.length}")
          destTotal + 1 + right.length
        }
      }
    ).sum
    println(s"Distance: $dist")
  }

  partOne()
}
