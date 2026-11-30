package nl.njtromp.adventofcode

class Day08 extends Puzzle[Long] {

  private type Pos = (x: Int, y: Int)

  private def swipe(width: Int, height: Int, instructions: List[String]): Set[Pos] =
    instructions.foldLeft(Set.empty[Pos]) {
      case (lit, instruction) => instruction match {
        case s"rect ${a}x$b" =>
          (0 until a.toInt).flatMap(x =>
            (0 until b.toInt).map(y => (x, y))
          ).toSet ++ lit
        case s"rotate row y=$a by $b" =>
          val row = lit.filter(_.y == a.toInt)
          (lit -- row) ++ (row.map {case (x, y) => ((x + b.toInt) % width, y)})
        case s"rotate column x=$a by $b" =>
          val column = lit.filter(_.x == a.toInt)
          (lit -- column) ++ (column.map {case (x, y) => (x, (y + b.toInt) % height)})
      }
    }

  private def showDisplay(lit: Set[Pos]): Long = {
    (0 to lit.map(_.y).max).foreach(y =>
      (0 to lit.map(_.x).max).foreach(x =>
        print(if lit.contains(x, y) then '#' else ' ')
      )
      println()
    )
    0
  }

  override def exampleAnswerPart1: Long = 6
  override def solvePart1(lines: List[String]): Long =
    if lines.length < 10 then
      swipe(7, 3, lines).size
    else
      swipe(50, 6, lines).size

  override def exampleAnswerPart2: Long = 0
  override def solvePart2(lines: List[String]): Long =
    if lines.length < 10 then
      showDisplay(swipe(7, 3, lines))
    else
      showDisplay(swipe(50, 6, lines))

}

@main def solveDay08(args: String*): Unit =
  new Day08().solvePuzzles()
