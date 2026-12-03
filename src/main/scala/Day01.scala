import scala.io.Source

object Day01 extends App {
  private def input = Source.fromResource("test/day01.txt").getLines()

  private def partOne() = {
    val results = input.toList.map(_.trim).groupBy(identity).view.mapValues(_.size)
      .toList.sortBy(item => -item._2).take(3).map(_._1.toLong).product
      println(results)
  }

  def partTwo() = {
    val results = input.toList.map(_.trim).groupBy(identity).view.mapValues(_.size)
      .toList.sortBy(item => item._2).take(3).map(_._1.toLong).product
    println(results)
  }

  partOne()
  partTwo()
}