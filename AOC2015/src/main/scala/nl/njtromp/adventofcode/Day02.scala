package nl.njtromp.adventofcode

class Day02 extends Puzzle[Long] {

  override def exampleAnswerPart1: Long = 58 + 43
  override def solvePart1(lines: List[String]): Long =
    lines.map {
      case s"${l}x${w}x${h}" =>
        val lw = l.toLong * w.toLong
        val wh = w.toLong * h.toLong
        val hl = h.toLong * l.toLong
        2 * lw + 2 * + wh + 2 * hl + Math.min(lw, Math.min(wh, hl))
    }
    .sum

  override def exampleAnswerPart2: Long = 34 + 14
  override def solvePart2(lines: List[String]): Long =
    val result = lines.map {
        case s"${l}x${w}x${h}" =>
          val sides = List(l.toLong, w.toLong, h.toLong).sorted
          2 * sides.take(2).sum + sides.product
      }
      .sum
    result
}

@main def solveDay02(args: String*): Unit =
  new Day02().solvePuzzles()
