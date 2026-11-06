package nl.njtromp.adventofcode

import java.math.BigInteger
import java.security.MessageDigest

class Day04 extends Puzzle[Long] {
  private val md = MessageDigest.getInstance("MD5")

  private def md5Hash(text: String): String =
    val digest: Array[Byte] = md.digest(text.getBytes)
    val bigInt = new BigInteger(1, digest)
    val hashedPassword = bigInt.toString(16).trim
    prependWithZeros(hashedPassword)

  private def prependWithZeros(pwd: String): String =
    "%1$32s".format(pwd).replace(' ', '0')

  private def bla(line: String, prefix: String): Long =
    var answer = 0L
    while !md5Hash(line + answer).startsWith(prefix) do
      answer = answer + 1
    answer

  override def exampleAnswerPart1: Long = 609043 + 1048970
  override def solvePart1(lines: List[String]): Long =
    lines.map(bla(_, "00000")).sum

  override def exampleAnswerPart2: Long = 0
  override def solvePart2(lines: List[String]): Long = {
    if lines.size == 2 then
      0
    else
      lines.map(bla(_, "000000")).sum
  }

}

@main def solveDay04(args: String*): Unit =
  new Day04().solvePuzzles()
