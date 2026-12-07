package nl.njtromp.adventofcode

import scala.annotation.tailrec

class Day06 extends Puzzle[String] with RouteFinding {

  private def findMiddleLight(lightConnections: Map[Int, List[Int]]): Int =
    @tailrec
    def findMiddleList(outerLights: Set[Int], lights: Set[Int]): Int =
      if outerLights.size == 1 then
        outerLights.head
      else
        val innerLights = outerLights.flatMap(lightConnections(_).toSet).intersect(lights)
        findMiddleList(innerLights, lights.diff(outerLights))
    val outerLights = lightConnections.filter(_._2.size == 2)
    findMiddleList(outerLights.keySet, lightConnections.keySet)

  private def findCoordinate(light: Int, lightConnections: Map[Int, List[Int]], knownCoordinates: Map[Int, Pos]): Pos =
    def findRoute(start: Int, finish: Int) =
      dijkstra(start, finish, lightConnections, (_, _) => 1)
    def createLine(start: Pos, finish: Pos, delta: Delta) =
      @tailrec
      def create(line: List[Pos]): Set[Pos] =
        if line.head == finish then
          line.toSet
        else
          create((line.head + delta) :: line)
      create(List(start))
    val circles = knownCoordinates.keySet.toList.map(knownPos =>
      val radius = findRoute(knownPos, light).size - 1
      val corners = Set(
        knownCoordinates(knownPos) + (-radius, 0),
        knownCoordinates(knownPos) + (0, radius),
        knownCoordinates(knownPos) + (radius, 0),
        knownCoordinates(knownPos) + (0, -radius),
      )
      corners.zip(corners.tail + corners.head).flatMap {
        case (start, finish) =>
          val delta = (finish - start) / radius
          createLine(start, finish, delta)
      }
    )
    val sameDistanceToKnownCoordinates = circles.head.intersect(circles(1)).intersect(circles.last)
    sameDistanceToKnownCoordinates.foldLeft((0, 0))(_ + _) / sameDistanceToKnownCoordinates.size

  private def parse(line: String): List[(Int, Int)] =
    val lights = line.split('-')
    lights.last.split(',')
      .flatMap(l => List((l.toInt, lights.head.toInt), (lights.head.toInt, l.toInt)))
      .toList

  override def exampleAnswerPart1: String = "6"
  override def solvePart1(lines: List[String]): String =
    val lights = lines.flatMap(parse).groupMap((k, _) => k)((_, v) => v)
    findMiddleLight(lights).toString

  override def exampleAnswerPart2: String = "12,22"
  override def solvePart2(lines: List[String]): String =
    val lightConnections = lines.flatMap(parse).groupMap((k, _) => k)((_, v) => v)
    val coordinate = if lightConnections.size <= 10 then
      findCoordinate(7, lightConnections, Map(1 -> (11, 20), 2 -> (10, 22), 3 -> (12, 20)))
    else
      findCoordinate(2026, lightConnections, Map(1 -> (47, 30), 2 -> (29, 59), 3 -> (56, 35)))
    s"$coordinate".tail.dropRight(1)

}

@main def solveDay06(args: String*): Unit =
  new Day06().solvePuzzles()
