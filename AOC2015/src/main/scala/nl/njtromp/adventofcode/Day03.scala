package nl.njtromp.adventofcode

import scala.collection.mutable
import scala.util.chaining.scalaUtilChainingOps

class Day03 extends Puzzle[Long] {
  private type Pos = (x: Int, y: Int)

  override def exampleAnswerPart1: Long = 4 + 2
  override def solvePart1(lines: List[String]): Long =
    (if lines.size == 4 then
      lines.take(2)
    else
      lines
      ).map(_.foldLeft(((0, 0), mutable.Map((0, 0) -> 1))) {
      case (positionAndDeliveries, move) =>
        val (pos, deliveries) = positionAndDeliveries
        val newPos = move match
          case '>' => (pos._1 + 1, pos._2)
          case '<' => (pos._1 - 1, pos._2)
          case '^' => (pos._1, pos._2 - 1)
          case 'v' => (pos._1, pos._2 + 1)
        (newPos, deliveries += (newPos -> (deliveries.getOrElse(newPos, 0) + 1)))
    }._2.size)
      .sum

  override def exampleAnswerPart2: Long = 3 + 11
  override def solvePart2(lines: List[String]): Long =
    (if lines.size == 4 then
      lines.drop(2)
    else
      lines
      ).map(_.foldLeft((((0, 0), (0, 0)), mutable.Map((0, 0) -> 2))) {
        case (positionsAndDeliveries, move) =>
          val ((pos1, pos2), deliveries) = positionsAndDeliveries
          val newPos = move match
            case '>' => (pos1._1 + 1, pos1._2)
            case '<' => (pos1._1 - 1, pos1._2)
            case '^' => (pos1._1, pos1._2 - 1)
            case 'v' => (pos1._1, pos1._2 + 1)
          ((pos2, newPos), deliveries += (newPos -> (deliveries.getOrElse(newPos, 0) + 1)))
      }._2.size)
      .sum


}

@main def solveDay03(args: String*): Unit =
  new Day03().solvePuzzles()
