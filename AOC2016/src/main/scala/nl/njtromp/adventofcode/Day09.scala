package nl.njtromp.adventofcode

import scala.annotation.tailrec

class Day09 extends Puzzle[Long] {

  private def decompress(compressed: String): Long =
    @tailrec
    def decompress(decompressed: Long, compressed: String): Long =
      if compressed.isEmpty then
        decompressed
      else if compressed.head == '(' then
        val instruction = compressed.tail.takeWhile(_ != ')')
        val remainder = compressed.drop(instruction.length + 2) // 2 is taking the '()' into account
        instruction match {
          case s"${length}x$repeats" =>
            decompress(decompressed + length.toInt * repeats.toInt, remainder.drop(length.toInt))
        }
      else
        decompress(decompressed + 1, compressed.tail)

    decompress(0, compressed)

  private def decompressRecursive(compressed: String): Long =
    def decompress(decompressed: Long, compressed: String): Long =
      if compressed.isEmpty then
        decompressed
      else if compressed.head == '(' then
        val instruction = compressed.tail.takeWhile(_ != ')')
        val remainder = compressed.drop(instruction.length + 2) // 2 is taking the '()' into account
        instruction match {
          case s"${length}x$repeats" =>
            val internal = remainder.take(length.toInt)
            decompress(decompressed + decompress(0, internal) * repeats.toInt, remainder.drop(length.toInt))
        }
      else
        decompress(decompressed + 1, compressed.tail)

    decompress(0, compressed)

  override def exampleAnswerPart1: Long = 6 + 7 + 9 + 11 + 6 + 18
  override def solvePart1(lines: List[String]): Long =
    (if lines.length > 1 then
      lines.take(6)
     else
      lines
      )
      .map(decompress).sum

  override def exampleAnswerPart2: Long = 9 + 20 + 241920 + 445
  override def solvePart2(lines: List[String]): Long =
    (if lines.length > 1 then
      lines.drop(6)
    else
      lines
      )
      .map(decompressRecursive).sum


}

@main def solveDay09(args: String*): Unit =
  new Day09().solvePuzzles()
