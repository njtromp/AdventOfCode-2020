package nl.njtromp.adventofcode

import scala.annotation.tailrec

class Day02 extends Puzzle[Long] {

  private val waypointOrder = "roygbv"
  private val rarrangedWaypointOrder = "rvbgyo"

  private def driveRobot(program: String): Long =
    @tailrec
    def drive(pos: Int, program: String, distance: Long): Long =
      if program.isEmpty then
        distance
      else
        val newPos = waypointOrder.indexOf(program.head)
        val distanceTraveled = if newPos <= pos then
          waypointOrder.length + (newPos - pos)
        else
          newPos - pos
        drive(newPos, program.tail, distance + distanceTraveled)
    drive(0, program, 0)

  private def rearrange(program: String): String =
    rarrangedWaypointOrder.map(w => s"$w" * program.count(_ == w)).mkString

  override def exampleAnswerPart1: Long = 16 + 11 + 30 + 35
  override def solvePart1(lines: List[String]): Long =
    if lines.length > 1 then
      lines.take(4).map(driveRobot).sum
    else
      lines.map(driveRobot).sum

  override def exampleAnswerPart2: Long = 32 + 33 + 55 + 103
  override def solvePart2(lines: List[String]): Long =
    if lines.length > 1 then
      lines.drop(4).map(program => driveRobot(rearrange(program))).sum
    else
      lines.map(program => driveRobot(rearrange(program))).sum

}

@main def solveDay02(args: String*): Unit =
  new Day02().solvePuzzles()
