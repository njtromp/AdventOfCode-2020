package nl.njtromp.adventofcode

import scala.annotation.tailrec

class Day11 extends Puzzle[Long] {
  private val AccValueConditional = "acc = acc ([-+]) (-?\\d+) if acc ([<>]) (-?\\d+)".r
  private val ValueAccConditional = "acc = (-?\\d+) ([-+]) acc if acc ([<>]) (-?\\d+)".r
  private val AccValue = "acc = acc ([-+]) (-?\\d+)".r
  private val ValueAcc = "acc = (-?\\d+) ([-+]) acc".r

  private abstract class Instruction {
    def execute(acc: Long): Long
    def executeReverse(acc: Long): Set[Long]
  }
  private case class AddValue(value: Long) extends Instruction {
    override def execute(acc: Long): Long = acc + value
    override def executeReverse(acc: Long): Set[Long] = Set(acc - value)
  }
  private case class AddValueConditional(value: Long, condition: (acc: Long) => Boolean) extends Instruction {
    override def execute(acc: Long): Long = if condition(acc) then acc + value else acc
    override def executeReverse(acc: Long): Set[Long] =
      val previousAcc = acc - value
      (if condition(previousAcc) then Set(previousAcc) else Set.empty) ++ (if !condition(acc) then Set(acc) else Set.empty)
  }
  private case class SubtractValue(value: Long) extends Instruction {
    override def execute(acc: Long): Long = acc - value
    override def executeReverse(acc: Long): Set[Long] = Set(acc + value)
  }
  private case class SubtractValueConditional(value: Long, condition: (acc: Long) => Boolean) extends Instruction {
    override def execute(acc: Long): Long = if condition(acc) then acc - value else acc
    override def executeReverse(acc: Long): Set[Long] =
      val previousAcc = acc + value
      (if condition(previousAcc) then Set(previousAcc) else Set.empty) ++ (if !condition(acc) then Set(acc) else Set.empty)
  }
  private case class SubtractAcc(value: Long) extends Instruction {
    override def execute(acc: Long): Long = value - acc
    override def executeReverse(acc: Long): Set[Long] = Set(value - acc)
  }
  private case class SubtractAccConditional(value: Long, condition: (acc: Long) => Boolean) extends Instruction {
    override def execute(acc: Long): Long = if condition(acc) then value - acc else acc
    override def executeReverse(acc: Long): Set[Long] =
      val previousAcc = value - acc
      (if condition(previousAcc) then Set(previousAcc) else Set.empty) ++ (if !condition(acc) then Set(acc) else Set.empty)
  }

  private def parse(line: String): Instruction = {
    line match {
      case AccValueConditional(plusMinus, value, op, limit) =>
        val condition = if op == "<" then (acc: Long) => acc < limit.toLong else (acc: Long) => acc > limit.toLong
        if plusMinus == "+" then AddValueConditional(value.toLong, condition) else SubtractValueConditional(value.toLong, condition)
      case ValueAccConditional(value, plusMinus, op, limit) =>
        val condition = if op == "<" then (acc: Long) => acc < limit.toLong else (acc: Long) => acc > limit.toLong
        if plusMinus == "+" then AddValueConditional(value.toLong, condition) else SubtractAccConditional(value.toLong, condition)
      case AccValue(plusMinus, value) =>
        if plusMinus == "+" then AddValue(value.toLong) else SubtractValue(value.toLong)
      case ValueAcc(value, plusMinus) =>
        if plusMinus == "+" then AddValue(value.toLong) else SubtractAcc(value.toLong)
    }
  }

  @tailrec
  private def executeReverse(accs: Set[Long], instructions: List[Instruction]): Set[Long] = {
    if instructions.isEmpty then
      accs
    else
      executeReverse(accs.flatMap(instructions.head.executeReverse), instructions.tail)
  }

  override def exampleAnswerPart1: Long = 3545
  override def solvePart1(lines: List[String]): Long =
    lines.map(parse).foldLeft(2026L)((acc, instruction) => instruction.execute(acc))

  override def exampleAnswerPart2: Long = 40
  override def solvePart2(lines: List[String]): Long =
    executeReverse(Set(2026L), lines.map(parse).reverse).size

}

@main def solveDay11(args: String*): Unit =
  new Day11().solvePuzzles()
