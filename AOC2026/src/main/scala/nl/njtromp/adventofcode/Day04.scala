package nl.njtromp.adventofcode

class Day04 extends Puzzle[Long] {

  private def createInstructions(target: String): Long =
    def combine(pattern: String, slide: String): String =
      pattern.zip(slide).map { case (p, s) => if p == '?' then s else p }.mkString
    def isMatch(pattern: String, slide: String): Boolean =
      pattern.zip(slide).forall { case (p, s) => p == '?' || p == s || s == '?'}
    (1 to target.length).find(length =>
        target.sliding(length, length).foldLeft(("?" * length, true)) {
          case ((pattern, isMatching), slide) =>
            if isMatching && isMatch(pattern.take(slide.length), slide) then
              (combine(pattern, slide), true)
            else
              (pattern, false)
        }._2
    ).getOrElse(0)

  override def exampleAnswerPart1: Long = 2 + 3 + 2 + 5 + 4 + 1 + 1
  override def solvePart1(lines: List[String]): Long =
    lines.splitOnEmptyLines.head.map(createInstructions).sum

  override def exampleAnswerPart2: Long = 16
  override def solvePart2(lines: List[String]): Long =
    createInstructions(lines.splitOnEmptyLines.last.mkString)

}

@main def solveDay04(args: String*): Unit =
  new Day04().solvePuzzles()
