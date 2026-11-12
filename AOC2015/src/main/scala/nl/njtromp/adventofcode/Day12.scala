package nl.njtromp.adventofcode

import io.circe._, io.circe.parser._

class Day12 extends Puzzle[Long] {

  private def sumValues(json: Json): Long =
    json.fold(
      jsonNull    = 0,
      jsonBoolean = b => 0,
      jsonNumber  = n => n.toLong.getOrElse(0),
      jsonString  = s => 0,
      jsonArray   = a => a.map(sumValues).sum,
      jsonObject  = o => o.values.map(sumValues).sum
    )

  private def sumValuesExcludingRed(json: Json): Long =
    json.fold(
      jsonNull    = 0,
      jsonBoolean = b => 0,
      jsonNumber  = n => n.toLong.getOrElse(0),
      jsonString  = s => 0,
      jsonArray   = a => a.map(sumValuesExcludingRed).sum,
      jsonObject  = o =>
        if o.values.exists(v => v.toString.equals("\"red\"")) then
          0
        else
          o.values.map(sumValuesExcludingRed).sum
    )

  override def exampleAnswerPart1: Long = 18
  override def solvePart1(lines: List[String]): Long =
    (if lines.length > 1 then
      lines.take(8)
    else
      lines
      )
      .map(parse).map {
        case Right(json) => sumValues(json)
        case Left(error) =>
          Console.err.println(s"Something fishy happend, caused by: $error")
          -1
      }
      .sum

  override def exampleAnswerPart2: Long = 16
  override def solvePart2(lines: List[String]): Long =
    (if lines.length > 1 then
      lines.drop(8)
    else
      lines
      )
      .map(parse).map {
      case Right(json) => sumValuesExcludingRed(json)
      case Left(error) =>
        Console.err.println(s"Something fishy happend, caused by: $error")
        -1
    }
    .sum

}

@main def solveDay12(args: String*): Unit =
  new Day12().solvePuzzles()
