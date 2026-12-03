import scala.io.Source

object Day03 extends App{
  private def input() = Source.fromResource("test/day03.txt").getLines()
  private val Tree = '#'

  private def partOne(): Unit = {
    val map = input().toList.map(_.toCharArray).toArray

    def squares(leftmostCorner: (Int, Int)): Int = {
      val row = map(leftmostCorner._1)
      //drop first x cause we only need to check squares with this position in top leftmost corner
      val allTreePositionsInRow = row.zipWithIndex.drop(leftmostCorner._2+1).filter(_._1 == Tree).map(_._2)
      // candidates to check
      allTreePositionsInRow.filter(
        treepos => {
          val sqSide = treepos - leftmostCorner._2
          val nextRow = leftmostCorner._1+sqSide
          //println(s"considering square: $leftmostCorner, ${(leftmostCorner._1, treepos)}, ${(treepos,nextRow)}, ${(leftmostCorner._1,nextRow)}")
          nextRow < row.length &&map(nextRow)(leftmostCorner._2) == Tree && map(nextRow)(treepos) ==Tree
        }
      ).count(_ => true)
    }
    val xSize = map.length
    val ySize = map.head.length
    val res = (0 until xSize).map( xPos =>
      (0 until ySize).map( yPos =>
        {
          if(map(xPos)(yPos) == Tree){
            squares((xPos, yPos))
          }else{
            0
          }
        }
      ).sum
    ).sum
    println(s"Res: $res")
  }

  partOne()
}
