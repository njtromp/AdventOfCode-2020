package nl.njtromp.adventofcode

import scala.annotation.tailrec

class Day11 extends Puzzle[String] {

  private def validate(password: String): Boolean =
    val straights = password.sliding(3).filter(t => t.head + 1 == t(1) && t(1) + 1 == t.last).toList
    def noIOL: Boolean = "iol".forall(!password.contains(_))
    def pairs: Boolean =
      val pairs = password
        .toSet
        .filter(c => password.count(_ == c) >= 2)
      pairs.size >= 2 && pairs.count(c => password.lastIndexOf(s"$c$c") >= 0) >= 2
    straights.nonEmpty && noIOL && pairs

  private def findNextPassword(password: String): String =
    val newPassword = password.toArray
    @tailrec
    def nextChar(i: Int): String =
      if i < 0 then
        newPassword.mkString
      else
        if newPassword(i) == 'z' then
          newPassword(i) = 'a'
          nextChar(i - 1)
        else
          newPassword(i) = (newPassword(i) + 1).toChar
          newPassword.mkString
    while !validate(nextChar(password.length - 1)) do
      ()
    newPassword.mkString

  override def exampleAnswerPart1: String = "abcbbxcc"
  override def solvePart1(lines: List[String]): String =
    println(lines.head)
    findNextPassword(lines.head)

  override def exampleAnswerPart2: String = "abcbbxdd"
  override def solvePart2(lines: List[String]): String =
    findNextPassword(findNextPassword(lines.head))

}

@main def solveDay11(args: String*): Unit =
  new Day11().solvePuzzles()
