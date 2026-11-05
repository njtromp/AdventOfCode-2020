package nl.njtromp.adventofcode

class Day01 extends Puzzle[Long] {

  override def exampleAnswerPart1: Long = 3
  override def solvePart1(lines: List[String]): Long =
    (if lines.size < 20 then
      lines.splitOnEmptyLines.head
    else
      lines
    ).map(_.toLong).sum


  override def exampleAnswerPart2: Long = 10
  override def solvePart2(lines: List[String]): Long =
    val changes = (if lines.size < 20 then
      lines.splitOnEmptyLines.last
    else
      lines
      )
      .map(_.toLong)
      .toArray
    val freqs = scala.collection.mutable.Set.empty[Long]
    var freq = 0L
    var i = 0
    var exists = false
    while !exists do
      freq = freq + changes(i)
      exists = freqs.contains(freq)
      i = (i + 1) % changes.length
      freqs += freq
    freq

}

@main def solveDay01(args: String*): Unit =
  new Day01().solvePuzzles()
