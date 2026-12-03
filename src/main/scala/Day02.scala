import scala.io.Source

object Day02 extends App {
  private val path = "roygbvroygbvroygbvroygbvroygbvroygbvroygbvroygbv"
  private def input() = Source.fromResource("test/day02.txt").getLines()

  //todo can be simplified due to repeats
  def partOne(program: String): Int = {

    var position = 0
    val dist = program.map(
      instruction => {
        //println(s"Position ${position}")
        val right = path.drop(position + 1)
        val destinationToRight = right.zipWithIndex.find { case (char, _) => char == instruction }.map(_._2)
        if (destinationToRight.isDefined) {
          position = position + destinationToRight.get + 1
          //println(s"A: ${destinationToRight.get + 1}")
          destinationToRight.get + 1
        } else {
          //println("Passing start")
          val destTotal = path.zipWithIndex.find { case (char, _) => char == instruction }.map(_._2).get
          position = (position + destTotal + 1 + right.length) % path.length
          // println(s"A: ${destTotal + 1 + right.length}")
          destTotal + 1 + right.length
        }
      }
    ).sum
    dist
  }


  def partTwo() = {
    val occurences = input().next().toCharArray.toList.groupMapReduce(identity)(_ => 1)(_ + _)

    //roygbv
    //first all v then b then g then y then o then r
    def repeat(c: Char) = c.toString * occurences.getOrElse(c, 0)

    val longestProgram = "rvbgyo".map(repeat).mkString
    println(s"Longest program: $longestProgram")
    println(s"Longest program dist: ${partOne(longestProgram)}")

  }

  println(s"Dist: ${partOne(input().next())}")
  partTwo()
}
