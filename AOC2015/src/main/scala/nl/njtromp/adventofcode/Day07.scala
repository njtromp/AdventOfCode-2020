package nl.njtromp.adventofcode

import scala.collection.mutable

class Day07 extends Puzzle[Long] {

  private def isANumber(input: String): Boolean =
    "[0-9]+".r.matches(input)

  private abstract class Port(output: String) {
    Port.ports(output) = this
    def activate(): Int
  }

  private object Port {
    val ports = mutable.Map.empty[String, Port]
  }

  private case class Source(value: String, output: String) extends Port(output) {
    private var cache: Option[Int] = None
    override def activate(): Int =
      cache match
        case None =>
          val result = if isANumber(value) then
            value.toInt
          else
            Port.ports(value).activate() & 0xFFFF
          cache = Some(result)
          result
        case Some(result) => result
  }

  private case class UnaryPort(input: String, f: Int => Int, output: String) extends Port(output) {
    private var cache: Option[Int] = None
    if isANumber(input) then
      Source(input, input)
    override def activate(): Int =
      cache match
        case None =>
          val result = f.apply(Port.ports(input).activate()) & 0xFFFF
          cache = Some(result)
          result
        case Some(result) => result
  }

  private case class BinaryPort(input1: String, input2: String, f: (Int, Int) => Int, output: String) extends Port(output) {
    private var cache: Option[Int] = None
    if isANumber(input1) then
      Source(input1, input1)
    if isANumber(input2) then
      Source(input2, input2)
    override def activate(): Int =
      cache match
        case None =>
          val result = f.apply(Port.ports(input1).activate(), Port.ports(input2).activate()) & 0xFFFF
          cache = Some(result)
          result
        case Some(result) => result
  }

  private def execute(instructions: List[String]): Map[String, Port] =
    instructions.foreach {
      case s"$input1 AND $input2 -> $output" =>
        BinaryPort(input1, input2, _ & _, output)
      case s"$input1 OR $input2 -> $output" =>
        BinaryPort(input1, input2, _ | _, output)
      case s"$input LSHIFT $move -> $output" =>
        UnaryPort(input, _ << move.toInt, output)
      case s"$input RSHIFT $move -> $output" =>
        UnaryPort(input, _ >> move.toInt, output)
      case s"NOT $input -> $output" =>
        UnaryPort(input, _ ^ 0xFFFF, output)
      case s"$value -> $wire" =>
        Source(value, wire)
    }
    Port.ports.toMap

  private var valueA = 0
  override def exampleAnswerPart1: Long = 114
  override def solvePart1(lines: List[String]): Long =
    val ports = execute(lines)
    valueA = if lines.size < 10 then
      ports("g").activate()
    else
      ports("a").activate()
    valueA

  override def exampleAnswerPart2: Long = 114
  override def solvePart2(lines: List[String]): Long =
    val ports = execute(lines :+ s"$valueA -> b")
    if lines.size < 10 then
      ports("g").activate()
    else
      ports("a").activate()

}

@main def solveDay07(args: String*): Unit =
  new Day07().solvePuzzles()
