package nl.njtromp.adventofcode

import scala.annotation.tailrec

class Day25 extends Puzzle[Long] {

  private def generateCode(row: Int, column: Int): Long =
    @tailrec
    def generate(code: Long, count: Int): Long =
      if count == 1 then
        code
      else
        generate((code * 252533) % 33554393, count - 1)
    generate(20151125, codeIndex(row, column))

  private def codeIndex(row: Int, column: Int) =
    1 + (1 to row - 1).sum + (row) * (column - 1) + (1 to column - 1).sum

  override def exampleAnswerPart1: Long = 17552253
  override def solvePart1(lines: List[String]): Long = {
    lines.map {
      case s"To continue, please consult the code grid in the manual.  Enter the code at row $row, column $column." =>
        generateCode(row.toInt, column.toInt)
    }.head
  }

  override def exampleAnswerPart2: Long = 0
  override def solvePart2(lines: List[String]): Long =
    -1

}

@main def solveDay25(args: String*): Unit =
  new Day25().solvePuzzles()
