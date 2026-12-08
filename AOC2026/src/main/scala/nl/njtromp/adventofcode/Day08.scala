package nl.njtromp.adventofcode

import scala.annotation.tailrec

class Day08 extends Puzzle[String] {

  private def generatePassword(seed: String, start: Int, length: Int): String =
    @tailrec
    def generate(seed: String, seedLength: Int): String =
      if seed.length + seedLength >= start + length then
        val relativeStart = start - seedLength
        seed.slice(relativeStart, relativeStart + length)
      else
        generate(seed.tail + seed.take(seedLength).reverse, seedLength + 1)
    generate(seed, 1)

  private def generateSeed(seed: String, start: Long, length: Int): String =
    // Step k appends reverse(S[k-1 .. 2k-2]), so block k covers [n + k(k-1)/2, n + k(k+1)/2).
    // A position in block k is a copy of an earlier position (~sqrt(8p)), so map back until inside the seed.
    def charAt(pos: Long): Char =
      @tailrec
      def blockOf(q: Long, k: Long): Long =
        if k * (k - 1) / 2 > q then blockOf(q, k - 1)
        else if k * (k + 1) / 2 <= q then blockOf(q, k + 1)
        else k
      @tailrec
      def resolve(p: Long): Char =
        if p < seed.length then seed(p.toInt)
        else
          val q = p - seed.length
          val k = blockOf(q, (math.sqrt(8.0 * q + 1).toLong + 1) / 2)
          resolve(2 * k - 2 - (q - k * (k - 1) / 2))
      resolve(pos)
    (0 until length).map(i => charAt(start - 1 + i)).mkString

  override def exampleAnswerPart1: String = "dceacbed"
  override def solvePart1(lines: List[String]): String =
    val seed :: start :: length :: _ = lines.map(_.split(':').last).map(_.trim).runtimeChecked
    generatePassword(seed, start.toInt, length.toInt)

  override def exampleAnswerPart2: String = "edebcaac"
  override def solvePart2(lines: List[String]): String =
    val seed :: start :: length :: _ = lines.map(_.split(':').last).map(_.trim).runtimeChecked
    generateSeed(seed, 100000000000000L + start.toInt, length.toInt)

}

@main def solveDay08(args: String*): Unit =
  new Day08().solvePuzzles()
