package nl.njtromp.adventofcode

class Day15 extends Puzzle[Long] {

  private case class Disc(id: Int, numberOfPositions: Int, startPosition: Int) {
    def canPass(time: Int): Boolean =
      (startPosition + time) % numberOfPositions == 0
  }

  private def parse(line: String): Disc =
    line match {
      case s"Disc #$id has $numberOfPositions positions; at time=$startTime, it is at position $startPositon." => Disc(id.toInt, numberOfPositions.toInt, startPositon.toInt)
    }

  override def exampleAnswerPart1: Long = 5
  override def solvePart1(lines: List[String]): Long =
    val discs = lines.map(parse)
    (0 to 1000000).find(t =>
      discs.foldLeft(t + 1, true)((tf, d) =>
        // Don't care any more since there is no fit
        if tf._2 then
          (tf._1 + 1, d.canPass(tf._1))
        else
          tf
      )._2
    ).get

  override def exampleAnswerPart2: Long = 85
  override def solvePart2(lines: List[String]): Long =
    val discs = lines.map(parse) :+ Disc(11, 11, 0)
    (0 to 10000000).find(t =>
      discs.foldLeft(t + 1, true)((tf, d) =>
        // Don't care any more since there is no fit
        if tf._2 then
          (tf._1 + 1, d.canPass(tf._1))
        else
          tf
      )._2
    ).get


}

@main def solveDay15(args: String*): Unit =
  new Day15().solvePuzzles()
