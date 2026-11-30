package nl.njtromp.adventofcode

import scala.annotation.tailrec

class Day18 extends Puzzle[Long] {

  private def nextRow(row: String): String =
    val markers = List("^^.", "^..", ".^^", "..^")
    val extendedRow = s".$row."
    (1 to row.length).map(i =>
      if markers.contains(extendedRow.substring(i - 1, i + 2)) then "^" else ".").mkString

  @tailrec
  private def countSafeTiles(safeTiles: Int, row: String, numberOfRows: Int): Int = {
    if numberOfRows == 0 then
      safeTiles
    else
      countSafeTiles(safeTiles + row.count(_ == '.'), nextRow(row), numberOfRows - 1)
  }

  override def exampleAnswerPart1: Long = 38
  override def solvePart1(lines: List[String]): Long =
    if lines.head.length < 20 then
      countSafeTiles(0, lines.head, 10)
    else
      countSafeTiles(0, lines.head, 40)

  override def exampleAnswerPart2: Long = 38
  override def solvePart2(lines: List[String]): Long =
    if lines.head.length < 20 then
      countSafeTiles(0, lines.head, 10)
    else
      countSafeTiles(0, lines.head, 400000)


}

@main def solveDay18(args: String*): Unit =
  new Day18().solvePuzzles()
