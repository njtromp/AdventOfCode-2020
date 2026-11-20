package nl.njtromp.adventofcode

class Day03 extends Puzzle[Long] {

  override def exampleAnswerPart1: Long = 0
  override def solvePart1(lines: List[String]): Long =
    lines
      .map(_.split(" ").filterNot(_.isEmpty).map(_.trim.toInt).sorted)
      .count(t => t.take(2).sum > t.last)

  override def exampleAnswerPart2: Long = 0
  override def solvePart2(lines: List[String]): Long =
    val rows = lines
      .map(_.split(" ").filterNot(_.isEmpty).map(_.trim.toInt))
    rows.head.indices.flatMap(i =>
        rows
          .map(_(i))
          .sliding(3, 3)
      )
      .map(_.sorted)
      .count(t => t.take(2).sum > t.last)

}

@main def solveDay03(args: String*): Unit =
  new Day03().solvePuzzles()
