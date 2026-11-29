package nl.njtromp.adventofcode

class Day13 extends Puzzle[Long] with RouteFinding {

  def isWall(secretNumber: Int)(pos: Pos): Boolean =
    val (y, x) = pos
    Integer.bitCount(x * x + 3 * x + 2 * x * y + y + y * y + secretNumber) % 2 == 1

  def neighbours(secretNumber: Int)(pos: Pos): List[Pos] =
    SQUARE.map(_ + pos).filter(p => p._1 >= 0 && p._2 >= 0).filterNot(isWall(secretNumber))

  override def exampleAnswerPart1: Long = 11
  override def solvePart1(lines: List[String]): Long =
    val secretNumber = lines.head.toInt
    if secretNumber == 10 then
      dijkstra((1, 1), (4, 7), neighbours(secretNumber), (_, _) => 1).size - 1
    else
      dijkstra((1, 1), (39, 31), neighbours(secretNumber), (_, _) => 1).size - 1

  override def exampleAnswerPart2: Long = 151
  override def solvePart2(lines: List[String]): Long =
    val secretNumber = lines.head.toInt
    (0 to 60).flatMap(y =>
      (0 to 60).map(x =>
        dijkstra((1, 1), (y, x), neighbours(secretNumber), (_, _) => 1).toSet
      ).filter(_.size <= 51).flatten
    ).toSet.size

}

@main def solveDay13(args: String*): Unit =
  new Day13().solvePuzzles()
