package nl.njtromp.adventofcode

import scala.annotation.tailrec

class Day20 extends Puzzle[Long] {

  private def combine(ranges: List[LongRange]): List[LongRange] =
    if ranges.size <= 1 then
      ranges
    else
      if ranges.head.isOverlapping(ranges(1)) || ranges.head.isAdjacent(ranges(1)) then
        combine(ranges.head.combine(ranges(1)) ++ ranges.drop(2))
      else
        ranges.head :: combine(ranges.tail)

  private def parse(line: String): LongRange =
    line match {
      case s"$first-$last" => LongRange(first.toLong, last.toLong)
    }

  private def freeIps(blocked: List[LongRange]): Long =
    @tailrec
    def freeIps(free: Long, blocked: List[LongRange]): Long =
      if blocked.length <= 1 then
        free
      else
        freeIps(free + blocked(1).first - blocked.head.last - 1, blocked.tail)
    freeIps(0, blocked)

  override def exampleAnswerPart1: Long = 3
  override def solvePart1(lines: List[String]): Long =
    combine(lines.map(parse).sortBy(_.first)).head.last + 1

  override def exampleAnswerPart2: Long = 1
  override def solvePart2(lines: List[String]): Long =
    freeIps(combine(lines.map(parse).sortBy(_.first)))

}

@main def solveDay20(args: String*): Unit =
  new Day20().solvePuzzles()
