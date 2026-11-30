package nl.njtromp.adventofcode

import scala.annotation.tailrec

class Day02 extends Puzzle[String] {

  private type Pos = (row: Int, column: Int)

  private val panel = Array(
    Array("1", "2", "3"),
    Array("4", "5", "6"),
    Array("7", "8", "9")
  )

  private val secondPanel = Array(
    Array("", "", "1", "", ""),
    Array("", "2", "3", "4", ""),
    Array("5", "6", "7", "8", "9"),
    Array("", "A", "B", "C", ""),
    Array("", "", "D", "", "")
  )

  private def findCode(start: String, moves: String, panel: Array[Array[String]]): String =
    @tailrec
    def findCode(pos: Pos, moves: String): String =
      if moves.isEmpty then
        panel(pos.row)(pos.column)
      else
        findCode(moves.head match {
          case 'U' =>
            val minRow = panel(pos.column).indexWhere(_ != "")
            (Math.max(if minRow >= 0 then minRow else 0, pos.row - 1), pos.column)
          case 'D' =>
            val maxRow = panel(pos.column).indexWhere(_ == "", panel(pos.column).length / 2) - 1
            (Math.min(if maxRow >= 0 then maxRow else panel.length - 1, pos.row + 1), pos.column)
          case 'L' =>
            val minColumn = panel(pos.row).indexWhere(_ != "")
            (pos.row, Math.max(if minColumn >= 0 then minColumn else 0, pos.column - 1))
          case 'R' =>
            val maxColumn = panel(pos.row).indexWhere(_ == "", panel(pos.row).length / 2) - 1
            (pos.row, Math.min(if maxColumn >= 0 then maxColumn else panel(pos.row).length - 1, pos.column + 1))
        }, moves.tail)
    val row = panel.indexWhere(_.contains(start))
    findCode((row, panel(row).indexWhere(_ == start)), moves)

  override def exampleAnswerPart1: String = "1985"
  override def solvePart1(lines: List[String]): String =
    lines.foldLeft("5", "") {
      case (acc, moves) =>
        val pos = findCode(acc._1, moves, panel)
        (pos, acc._2 + pos)
    }._2

  override def exampleAnswerPart2: String = "5DB3"
  override def solvePart2(lines: List[String]): String =
    lines.foldLeft("5", "") {
      case (acc, moves) =>
        val pos = findCode(acc._1, moves, secondPanel)
        (pos, acc._2 + pos)
    }._2

}

@main def solveDay02(args: String*): Unit =
  new Day02().solvePuzzles()
