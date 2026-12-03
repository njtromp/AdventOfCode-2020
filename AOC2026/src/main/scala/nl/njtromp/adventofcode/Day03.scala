package nl.njtromp.adventofcode

import scala.annotation.tailrec

class Day03 extends Puzzle[Long] with SimpleMapTypes {

  private def countSquares(map: SimpleMap[Char]): Long =
    val max = Math.min(map.width, map.height)
    val directions = Set(RIGHT, DOWN, DOWN_RIGHT)
    @tailrec
    def countSquares(points: List[Pos], squares: Set[Set[Pos]]): Long =
      if points.isEmpty then
        squares.size
      else
        val upperLeft = points.head
        val newSquares = (1 until max)
          .map(size => directions.map(delta => upperLeft + delta * size))
          .filter(_.forall(p => map.isOnMap(p)))
          .filter(_.forall(p => points.contains(p)))
        countSquares(points.tail, squares ++ newSquares)
    countSquares(map.find('#'), Set.empty)

  private def countSquaresRotated(map: SimpleMap[Char]): Long =
    val max = Math.min(map.width, map.height)
    val directions = Set(RIGHT, DOWN, DOWN_RIGHT)
    @tailrec
    def countSquares(points: List[Pos], squares: Set[Set[Pos]]): Long =
      if points.isEmpty then
        squares.size
      else
        val upperLeft = points.head
        val deltas: Set[Pos] = (1 until max).flatMap(y => (1 until max).map(x => (y, x))).toSet
        val newSquares = deltas.map(d =>
          val oneQuarter = upperLeft + d
          val twoQuarters = (oneQuarter.y + d.x, oneQuarter.x - d.y)
          val threeQuarters = (upperLeft.y + d.x, upperLeft.x - d.y)
          Set(upperLeft, oneQuarter, twoQuarters, threeQuarters)
          )
          .filter(_.forall(p => map.isOnMap(p)))
          .filter(_.forall(p => points.contains(p)))
        countSquares(points.tail, squares ++ newSquares)
    countSquares(map.find('#'), Set.empty)

  override def exampleAnswerPart1: Long = 4 * 1 + 4 * 2 + 5 + 30
  override def solvePart1(lines: List[String]): Long =
    val maps = lines.splitOnEmptyLines.map(SimpleMap(_))
    if maps.size == 1 then
      maps.map(countSquares).sum
    else
      maps.take(10).map(countSquares).sum

  override def exampleAnswerPart2: Long = 4 * 1 + 2 * 6 + 5 + 196
  override def solvePart2(lines: List[String]): Long =
    val maps = lines.splitOnEmptyLines.map(SimpleMap(_))
    if maps.size == 1 then
      maps.map(m => countSquares(m) + countSquaresRotated(m)).sum
    else
      maps.drop(10).map(m => countSquares(m) + countSquaresRotated(m)).sum

}

@main def solveDay03(args: String*): Unit =
  new Day03().solvePuzzles()
