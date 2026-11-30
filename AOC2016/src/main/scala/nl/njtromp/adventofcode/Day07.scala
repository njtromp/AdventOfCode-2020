package nl.njtromp.adventofcode

class Day07 extends Puzzle[Long] {

  private val HYPERNET = "\\[([^]]*)]".r
  private val SUPERNET = "\\[[^]]*]"

  private def hasABBA(part: String): Boolean =
    part.sliding(4, 1).exists(abba => abba.head == abba.last && abba(1) == abba(2) && abba.head != abba(1))

  private def isABA(aba: String): Boolean =
    aba.head == aba.last && aba.head != aba(1)

  private def supportsTLS(ip: String): Boolean =
    if HYPERNET.findAllIn(ip).forall(!hasABBA(_)) then
      ip.split(SUPERNET).exists(hasABBA)
    else
      false

  private def supportsSSL(ip: String): Boolean =
    val supernetABAs = ip.split(SUPERNET).flatMap(_.sliding(3, 1).filter(isABA)).toSet
    val hypernetBABs = HYPERNET.findAllIn(ip).flatMap(_.sliding(3, 1).filter(isABA)).toSet.map(aba => s"${aba(1)}${aba.head}${aba(1)}")
    hypernetBABs.intersect(supernetABAs).nonEmpty

  override def exampleAnswerPart1: Long = 2
  override def solvePart1(lines: List[String]): Long =
    (if lines.length < 10 then
      lines.take(4)
    else
      lines
      ).count(supportsTLS)

  override def exampleAnswerPart2: Long = 3
  override def solvePart2(lines: List[String]): Long =
    (if lines.length < 10 then
      lines.drop(4)
    else
      lines
      ).count(supportsSSL)

}

@main def solveDay07(args: String*): Unit =
  new Day07().solvePuzzles()
