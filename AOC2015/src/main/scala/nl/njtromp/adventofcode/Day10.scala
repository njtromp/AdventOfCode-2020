package nl.njtromp.adventofcode

import scala.annotation.tailrec

class Day10 extends Puzzle[Long] {

  @tailrec
  private def lookAndSay(look: String, say: String, turns: Int): String =
    if turns == 0 then
      look
    else if look.isEmpty then
      println(turns - 1)
      lookAndSay(say, "", turns - 1)
    else
      val size = look.takeWhile(_ == look.head).length
      lookAndSay(look.drop(size), say + size + look.head, turns)

  override def exampleAnswerPart1: Long = 82350
  override def solvePart1(lines: List[String]): Long =
    lookAndSay(lines.head, "", 40).length

  override def exampleAnswerPart2: Long = 1166642
  override def solvePart2(lines: List[String]): Long = {
    lookAndSay(lines.head, "", 50).length
  }

}

@main def solveDay10(args: String*): Unit =
  new Day10().solvePuzzles()
