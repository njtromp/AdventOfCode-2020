package nl.njtromp.adventofcode

class Day09 extends Puzzle[Long] {

  private def travelingSalesMan(connections: Map[String, List[(String, Int)]]): List[List[(String, Int)]] =
    def travelingSalesMan(path: List[(String, Int)]): List[List[(String, Int)]] =
      if path.length == connections.keys.size then
        List(path)
      else
        val neighbours = connections(path.head._1).filterNot(n => path.exists(_._1 == n._1))
        if neighbours.isEmpty then
          List.empty
        else
          neighbours.flatMap(neighbour => travelingSalesMan((neighbour._1, neighbour._2 + path.head._2) :: path))
    connections
      .keys
      .flatMap(start => travelingSalesMan(List((start, 0))))
      .toList

  override def exampleAnswerPart1: Long = 605
  override def solvePart1(lines: List[String]): Long =
    travelingSalesMan(lines.flatMap {
      case s"$start to $finish = $distance" =>
        Map(
          start -> (finish, distance.toInt),
          finish -> (start, distance.toInt)
        )
    }.groupMap(_._1)(_._2)
    )
      .minBy(_.head._2)
      .head._2

  override def exampleAnswerPart2: Long = 982
  override def solvePart2(lines: List[String]): Long =
    travelingSalesMan(lines.flatMap {
      case s"$start to $finish = $distance" =>
        Map(
          start -> (finish, distance.toInt),
          finish -> (start, distance.toInt)
        )
    }.groupMap(_._1)(_._2)
    )
      .maxBy(_.head._2)
      .head._2

}

@main def solveDay09(args: String*): Unit =
  new Day09().solvePuzzles()
