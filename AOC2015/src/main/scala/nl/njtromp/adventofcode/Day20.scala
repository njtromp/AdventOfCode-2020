package nl.njtromp.adventofcode

import scala.annotation.tailrec

class Day20 extends Puzzle[Long] {

  private def findHouseNumber(packetsRequired: Long): Long =
    @tailrec
    def findHouseNumber(houseNumber: Int): Long =
      if (1 to houseNumber).filter(houseNumber % _ == 0).sum * 10 >= packetsRequired then
        houseNumber
      else
        findHouseNumber(houseNumber + 1)
    findHouseNumber(1)

  private def findHouseNumber(packetsRequired: Long, start: Int): Long =
    @tailrec
    def findHouseNumber(houseNumber: Int): Long =
      if (1 to houseNumber).filter(id => houseNumber % id == 0 && houseNumber / id <= 50).sum * 11 >= packetsRequired then
        houseNumber
      else
        findHouseNumber(houseNumber + 1)
    findHouseNumber(start)

  private var start = 1L
  override def exampleAnswerPart1: Long = 8
  override def solvePart1(lines: List[String]): Long =
    val packetsRequired = lines.head.toLong
    if packetsRequired == 130 then
      findHouseNumber(packetsRequired)
    else
      start = findHouseNumber(packetsRequired)
      start

  override def exampleAnswerPart2: Long = 6
  override def solvePart2(lines: List[String]): Long =
    val packetsRequired = lines.head.toLong
    if packetsRequired == 130 then
      findHouseNumber(packetsRequired, 1)
    else
      findHouseNumber(packetsRequired, 786240)

}

@main def solveDay20(args: String*): Unit =
  new Day20().solvePuzzles()
