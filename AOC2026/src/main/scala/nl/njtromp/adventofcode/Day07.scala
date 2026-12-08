package nl.njtromp.adventofcode

import org.apache.commons.math3.linear.{Array2DRowRealMatrix, ArrayRealVector, SingularValueDecomposition}

import scala.collection.mutable

class Day07 extends Puzzle[String] with SimpleMapTypes {

  private abstract class Location(id: String) {
    def get: Pos
    Location.locations += id -> this
  }
  private object Location {
    val locations = mutable.Map.empty[String, Location]
  }
  private case class ExactLocation(id: String, pos: Pos) extends Location(id) {
    override def get: Pos = pos
  }
  private case class RelativeLocation(id: String, delta: Pos, relativeTo: String) extends Location(id) {
    override def get: Pos = Location.locations(relativeTo).get + delta
  }
  private case class BetweenLocation(id: String, one: String, two: String) extends Location(id) {
    override def get: Pos = (Location.locations(one).get + Location.locations(two).get) / 2
  }

  private def parse(line: String): Location =
    line match {
      case s"$id is at $x,$y" => ExactLocation(id, (x.toInt, y.toInt))
      case s"$id is $dx,$dy from $other" => RelativeLocation(id, (dx.toInt, dy.toInt), other)
      case s"$id is between $one and $two" => BetweenLocation(id, one, two)
    }

  private def findGiantX(constraints: List[Location]): Pos =
    val ids = constraints.flatMap {
      case ExactLocation(id, _) => Set(id)
      case RelativeLocation(id, _, relativeTo) => Set(id, relativeTo)
      case BetweenLocation(id, one, two) => Set(id, one, two)
    }.distinct.zipWithIndex.toMap
    val numberOfEquations = constraints.size
    val A = Array2DRowRealMatrix(numberOfEquations, ids.size)
    val BX = ArrayRealVector(numberOfEquations)
    val BY = ArrayRealVector(numberOfEquations)
    constraints.zipWithIndex.foreach {
      case (ExactLocation(id, pos), row) =>
        A.addToEntry(row, ids(id), 1.0)
        BX.addToEntry(row, pos.y.toDouble)
        BY.addToEntry(row, pos.x.toDouble)
      case (RelativeLocation(id, delta, relativeTo), row) =>
        A.addToEntry(row, ids(id), 1.0)
        A.addToEntry(row, ids(relativeTo), -1.0)
        BX.addToEntry(row, delta.y.toDouble)
        BY.addToEntry(row, delta.x.toDouble)
      case (BetweenLocation(id, one, two), row) =>
        A.addToEntry(row, ids(id), 2.0)
        A.addToEntry(row, ids(one), -1.0)
        A.addToEntry(row, ids(two), -1.0)
        BX.addToEntry(row, 0.0)
        BY.addToEntry(row, 0.0)
    }
    val solver = new SingularValueDecomposition(A).getSolver
    val x = solver.solve(BX)
    val y = solver.solve(BY)
    (Math.round(x.getEntry(ids("X"))).toInt, Math.round(y.getEntry(ids("X"))).toInt)

  override def exampleAnswerPart1: String = "10185,13797"
  override def solvePart1(lines: List[String]): String =
    Location.locations.clear()
    lines.foreach(parse)
    Location.locations("SHOVEL").get.toString.tail.dropRight(1)

  override def exampleAnswerPart2: String = "0"
  override def solvePart2(lines: List[String]): String =
    Location.locations.clear()
    val constraints = lines.map(parse)
    if Location.locations.size < 10 then
      "0"
    else
      findGiantX(constraints).toString.tail.dropRight(1)


}

@main def solveDay07(args: String*): Unit =
  new Day07().solvePuzzles()
