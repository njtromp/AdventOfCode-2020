package nl.njtromp.adventofcode

class Day10 extends Puzzle[Long] with RouteFinding {

  private def moveRobotsToShelter(map: SimpleMap[Char]): Long =
//    println(s"Solving: ${map.height}x${map.width}")
    val robots = map.find('@')
    val shelters = map.find('S')
    val neighbours = List(UP, DOWN, LEFT, RIGHT)
    var id = -1
    robots.flatMap(r =>
      id = id + 1
      shelters.map(s => {
      val route = dijkstra(map, (_, t) => t == '.' || t == 'S', r, s)
//      if route.nonEmpty then println(s"Route $id: ${route.zip(route.tail).map(_ - _)}")
      Math.max(0, route.size - 1)
    }
    )).sum

  private def moveRobotsAsOneToShelter(map: SimpleMap[Char]): Long =
    println(s"Solving: ${map.height}x${map.width}")
    val (robots, shelters) = /*if map.height == 7 && map.width == 73 then {
      val unique = Set(0, 2, 4, 5, 8)
      (
        map.find('@').zipWithIndex.filter(ri => unique.contains(ri._2)).map(_._1),
        map.find('S').zipWithIndex.filter(ri => unique.contains(ri._2)).map(_._1)
      )
    } else*/
      (map.find('@'), map.find('S'))
    robots.foreach(map(_) = '.')
    shelters.foreach(map(_) = '.')
    def neighbours(robots: List[Pos]): List[List[Pos]] =
      List(UP, DOWN, LEFT, RIGHT)
        .filter(d => robots.exists(r => map(r + d) == '.'))
        .map(d => robots.map(r => if map(r + d) == '.' then r + d else r))
    Math.max(0, dijkstra(robots, shelters, neighbours, (_, _) => 1).size - 1)

  override def exampleAnswerPart1: Long = 28 * 36 * 48
  override def solvePart1(lines: List[String]): Long =
    println("Solving part 1")
    lines.splitOnEmptyLines.
      map(SimpleMap(_))
      .map(moveRobotsToShelter)
      .product

  override def exampleAnswerPart2: Long = 21 * 16 * 34
  override def solvePart2(lines: List[String]): Long =
    println("Solving part 2")
    val result = lines.splitOnEmptyLines
      .map(SimpleMap(_))
      .map(moveRobotsAsOneToShelter)
      .product
    if result <= 491754240 then
      Console.println(s"Result: $result is TOO LOW!!!!")
    result

}

@main def solveDay10(args: String*): Unit =
  new Day10().solvePuzzles()
