package nl.njtromp.adventofcode

import scala.annotation.tailrec

class Day09 extends Puzzle[Long] with SimpleMapTypes {

  private val baseCosts = Map(
    '|' -> 2,
    '-' -> 3,
    'F' -> 5,
    '7' -> 7,
    'L' -> 11,
    'J' -> 13
  )

  // Positions are shifted by one because of the added border
  private def positionFactor(p: Pos) =
    1 + (p.y - 1) + (p.x - 1) * 1000

  // The directions in which each trace connects to its neighbours
  private val connections: Map[Char, Set[Delta]] = Map(
    '|' -> Set(UP, DOWN),
    '-' -> Set(LEFT, RIGHT),
    'F' -> Set(DOWN, RIGHT),
    '7' -> Set(DOWN, LEFT),
    'L' -> Set(UP, RIGHT),
    'J' -> Set(UP, LEFT)
  )

  @tailrec
  private def fix(pcb: SimpleMap[Char]): SimpleMap[Char] =
    val needsFixing = pcb.find('.')
    def pointsTowards(p: Pos, d: Delta) = connections.getOrElse(pcb(p + d), Set.empty).contains(d.opposite)
    def isBroken(p: Pos, d: Delta) = pcb(p + d) == '.'
    def fits(p: Pos, trace: Char) =
      SQUARE.forall(d => isBroken(p, d) || connections(trace).contains(d) == pointsTowards(p, d))
    if needsFixing.isEmpty then
      pcb
    else
      val fixed = needsFixing.map(p =>
        connections.keys.filter(fits(p, _)).toList match
          case List(trace) =>
            pcb(p) = trace
            1
          case _ =>
            0
      ).sum
      if fixed == 0 then
        pcb
      else
        fix(pcb)

  private def costsOf(pcb: SimpleMap[Char]): Long =
    baseCosts.map {
      case (trace, baseCost) =>
        pcb.find(trace)
          .map(positionFactor(_).toLong)
          .sum * baseCost
    }.sum

  private def fixAndPrint(pcb: SimpleMap[Char]): Long = {
    val fixedPcb = fix(pcb)
    fixedPcb.rows().foreach(l => println(l.mkString))
    costsOf(fixedPcb)
  }

  override def exampleAnswerPart1: Long = 50104 + 290521 + 1853455
  override def solvePart1(lines: List[String]): Long =
    lines.splitOnEmptyLines
      .map(ls =>
        // Add extra borders, so we know that every neighbour is a valid position
        val topBottomBorder = "#" * (ls.head.length + 2)
        val result = (topBottomBorder :: ls.map(l => s"#$l#")) :+ topBottomBorder
        result
      )
      .map(SimpleMap(_))
      .map(fixAndPrint)
      .sum

  override def exampleAnswerPart2: Long = 50104 + 662985 + 2663193
  override def solvePart2(lines: List[String]): Long =
    lines.splitOnEmptyLines
      .map(ls =>
        // Add extra borders, so we know that every neighbour is a valid position
        val topBottomBorder = "#" * (ls.head.length + 2)
        val result = (topBottomBorder :: ls.map(l => s"#$l#")) :+ topBottomBorder
        result
      )
      .map(SimpleMap(_))
      .map(fixAndPrint)
      .sum

}

@main def solveDay09(args: String*): Unit =
  new Day09().solvePuzzles()
