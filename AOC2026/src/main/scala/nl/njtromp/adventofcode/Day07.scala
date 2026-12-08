package nl.njtromp.adventofcode

import org.apache.commons.math3.linear.{Array2DRowRealMatrix, ArrayRealVector, SingularValueDecomposition}

import scala.collection.mutable

class Day07 extends Puzzle[String] with SimpleMapTypes {

  private abstract class Location(id: String) {
    Location.locations += id -> this
    def get: Pos
    def addToRow(row: Int, columns: Map[String, Int], A: Array2DRowRealMatrix, BX: ArrayRealVector, BY: ArrayRealVector): Unit
  }
  private object Location {
    val locations = mutable.Map.empty[String, Location]
  }
  private case class ExactLocation(id: String, pos: Pos) extends Location(id) {
    override def get: Pos = pos
    override def addToRow(row: Int, columns: Map[String, Int], A: Array2DRowRealMatrix, BX: ArrayRealVector, BY: ArrayRealVector): Unit = {
      A.setEntry(row, columns(id), 1.0)
      // X and Y are swapped because of the definition in SimpleMapTypes
      BX.setEntry(row, pos.y.toDouble)
      BY.setEntry(row, pos.x.toDouble)
    }
  }
  private case class RelativeLocation(id: String, delta: Pos, relativeTo: String) extends Location(id) {
    override def get: Pos = Location.locations(relativeTo).get + delta
    override def addToRow(row: Int, columns: Map[String, Int], A: Array2DRowRealMatrix, BX: ArrayRealVector, BY: ArrayRealVector): Unit =
      A.setEntry(row, columns(id), 1.0)
      A.setEntry(row, columns(relativeTo), -1.0)
      // X and Y are swapped because of the definition in SimpleMapTypes
      BX.setEntry(row, delta.y.toDouble)
      BY.setEntry(row, delta.x.toDouble)

  }
  private case class BetweenLocation(id: String, one: String, two: String) extends Location(id) {
    override def get: Pos = (Location.locations(one).get + Location.locations(two).get) / 2
    override def addToRow(row: Int, columns: Map[String, Int], A: Array2DRowRealMatrix, BX: ArrayRealVector, BY: ArrayRealVector): Unit =
      A.setEntry(row, columns(id), 2.0)
      A.setEntry(row, columns(one), -1.0)
      A.setEntry(row, columns(two), -1.0)
      BX.setEntry(row, 0.0)
      BY.setEntry(row, 0.0)
  }

  private def parse(line: String): Location =
    line match {
      case s"$id is at $x,$y" => ExactLocation(id, (x.toInt, y.toInt))
      case s"$id is $dx,$dy from $other" => RelativeLocation(id, (dx.toInt, dy.toInt), other)
      case s"$id is between $one and $two" => BetweenLocation(id, one, two)
    }

  private def findGiantX(locations: List[Location]): Pos =
    val columns = locations.flatMap {
      case ExactLocation(id, _) => Set(id)
      case RelativeLocation(id, _, relativeTo) => Set(id, relativeTo)
      case BetweenLocation(id, one, two) => Set(id, one, two)
    }.distinct.zipWithIndex.toMap
    val numberOfEquations = locations.size
    val A = Array2DRowRealMatrix(numberOfEquations, columns.size)
    val BX = ArrayRealVector(numberOfEquations)
    val BY = ArrayRealVector(numberOfEquations)
    locations.zipWithIndex.foreach {
      case (location, row) => location.addToRow(row, columns, A, BX, BY)
    }
    val solver = new SingularValueDecomposition(A).getSolver
    val x = solver.solve(BX)
    val y = solver.solve(BY)
    (Math.round(x.getEntry(columns("X"))).toInt, Math.round(y.getEntry(columns("X"))).toInt)

  override def exampleAnswerPart1: String = "10185,13797"
  override def solvePart1(lines: List[String]): String =
    Location.locations.clear()
    lines.foreach(parse)
    Location.locations("SHOVEL").get.toString.tail.dropRight(1)

  override def exampleAnswerPart2: String = "0"
  override def solvePart2(lines: List[String]): String =
    Location.locations.clear()
    val locations = lines.map(parse)
    if Location.locations.size < 10 then
      "0"
    else
      findGiantX(locations).toString.tail.dropRight(1)


}

@main def solveDay07(args: String*): Unit =
  new Day07().solvePuzzles()
