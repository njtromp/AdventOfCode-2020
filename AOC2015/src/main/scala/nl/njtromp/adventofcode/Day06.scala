package nl.njtromp.adventofcode

class Day06 extends Puzzle[Long] {

  private def switchLights(grid: Array[Array[Boolean]], instruction: String): Unit =
    def switch(xs: Range, ys: Range, f: Boolean => Boolean): Unit =
      xs.foreach(x => ys.foreach(y => grid(x)(y) = f.apply(grid(x)(y))))
    instruction match
      case s"turn $onOff $x1,$y1 through $x2,$y2" => switch(x1.toInt to x2.toInt, y1.toInt to y2.toInt, _ => onOff.equals("on"))
      case s"toggle $x1,$y1 through $x2,$y2" => switch(x1.toInt to x2.toInt, y1.toInt to y2.toInt, b => !b)

  private def switchLights(grid: Array[Array[Int]], instruction: String): Unit =
    def switch(xs: Range, ys: Range, f: Int => Int): Unit =
      xs.foreach(x => ys.foreach(y => grid(x)(y) = Math.max(0, f.apply(grid(x)(y)))))
    instruction match
      case s"turn $onOff $x1,$y1 through $x2,$y2" => switch(x1.toInt to x2.toInt, y1.toInt to y2.toInt, b => b + (if onOff.equals("on") then 1 else -1))
      case s"toggle $x1,$y1 through $x2,$y2" => switch(x1.toInt to x2.toInt, y1.toInt to y2.toInt, b => b + 2)

  override def exampleAnswerPart1: Long = 1000000 - 1000 - 4
  override def solvePart1(lines: List[String]): Long =
    val grid = Array.ofDim[Boolean](1000, 1000)
    lines.foreach(switchLights(grid, _))
    grid.map(_.count(b => b)).sum


  override def exampleAnswerPart2: Long = 1001996
  override def solvePart2(lines: List[String]): Long =
    val grid = Array.ofDim[Int](1000, 1000)
    lines.foreach(switchLights(grid, _))
    grid.map(_.sum).sum

}

@main def solveDay06(args: String*): Unit =
  new Day06().solvePuzzles()
