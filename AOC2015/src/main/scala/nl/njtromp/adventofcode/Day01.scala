package nl.njtromp.adventofcode

class Day01 extends Puzzle[Long] {

  override def exampleAnswerPart1: Long = -3
  override def solvePart1(lines: List[String]): Long =
    lines.head.count(_ == '(') - lines.head.count(_ == ')')

  override def exampleAnswerPart2: Long = 5
  override def solvePart2(lines: List[String]): Long =
    val nothing: Option[Int] = None
    (if lines.size == 1 then
      lines.head
    else
      lines.last)
      .zipWithIndex
      .foldLeft((0, nothing)) {
        case (level, ii) =>
          level match {
            case (level, None) =>
              val newLevel = level + (if ii._1 == '(' then 1 else -1)
              if newLevel == -1 then
                (0, Some(ii._2))
              else
                (newLevel, None)
            case (_, Some(index)) =>
              level
          }
      }._2.get + 1

}

@main def solveDay01(args: String*): Unit =
  new Day01().solvePuzzles()
