package nl.njtromp.adventofcode

import scala.annotation.tailrec

class Day18 extends Puzzle[Long] with SimpleMapTypes {

  private def animate(allwaysOn: Set[Pos], map: SimpleMap[Char], gen: Int): Set[Pos] =
    @tailrec
    def animate(lights: Set[Pos], gen: Int): Set[Pos] = {
      if gen == 0 then
        lights
      else
        val newLights = (0 until map.height).flatMap(y =>
          (0 until map.width)
            .map(x => (y, x))
            .filter(p =>
              val neighbours = map
                .neighborPositions(p, ALL_DIRECTIONS)
                .toSet
              val switchedOnNeighbours = neighbours.intersect(lights).size
              if lights.contains(p) then
                switchedOnNeighbours == 2 || switchedOnNeighbours == 3
              else
                switchedOnNeighbours == 3
            )
        ).toSet
        animate(newLights ++ allwaysOn, gen - 1)
    }
    animate(map.find(_ == '#').toSet ++ allwaysOn, gen)

  override def exampleAnswerPart1: Long = 4
  override def solvePart1(lines: List[String]): Long =
    val map = SimpleMap(lines)
    if map.height < 10 then
      animate(Set.empty[Pos], map, 4).size
    else
      animate(Set.empty[Pos], map, 100).size

  override def exampleAnswerPart2: Long = 17
  override def solvePart2(lines: List[String]): Long =
    val map = SimpleMap(lines)
    val allwaysOn = Set((0, 0), (0, map.width - 1), (map.height - 1, 0), (map.height - 1, map.width - 1))
    if map.height < 10 then
      animate(allwaysOn, map, 5).size
    else
      animate(allwaysOn, map, 100).size

}

@main def solveDay18(args: String*): Unit =
  new Day18().solvePuzzles()
