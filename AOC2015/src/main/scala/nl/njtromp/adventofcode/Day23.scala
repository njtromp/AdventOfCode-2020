package nl.njtromp.adventofcode

import scala.collection.mutable

class Day23 extends Puzzle[Long] {

  private abstract class Instruction {
    def execute(regs: mutable.Map[String, Long]): Int
  }

  private case class HalfRegister(reg: String) extends Instruction {
    override def execute(regs: mutable.Map[String, Long]): Int =
      regs(reg) = regs(reg) / 2
      1
  }

  private case class TripleRegister(reg: String) extends Instruction {
    override def execute(regs: mutable.Map[String, Long]): Int =
      regs(reg) = regs(reg) * 3
      1
  }

  private case class IncrRegister(reg: String) extends Instruction {
    override def execute(regs: mutable.Map[String, Long]): Int =
      regs(reg) = regs(reg) + 1
      1
  }

  private case class Jump(offset: Int) extends Instruction {
    override def execute(regs: mutable.Map[String, Long]): Int =
      offset
  }

  private case class JumpIfEven(reg: String, offset: Int) extends Instruction {
    override def execute(regs: mutable.Map[String, Long]): Int =
      if regs(reg) % 2 == 0 then offset else 1
  }

  private case class JumpIfOne(reg: String, offset: Int) extends Instruction {
    override def execute(regs: mutable.Map[String, Long]): Int =
      if regs(reg) == 1 then offset else 1
  }

  private def execute(instructions: Array[Instruction], regs: mutable.Map[String, Long]): Map[String, Long] =
    var ip = 0
    while instructions.indices.contains(ip) do {
      val deltaIp = instructions(ip).execute(regs)
      ip = ip + deltaIp
    }
    regs.toMap

  private def parse(line: String): Instruction =
    line match
      case s"hlf $reg" => HalfRegister(reg)
      case s"tpl $reg" => TripleRegister(reg)
      case s"inc $reg" => IncrRegister(reg)
      case s"jmp $offset" => Jump(offset.toInt)
      case s"jie $reg, $offset" => JumpIfEven(reg, offset.toInt)
      case s"jio $reg, $offset" => JumpIfOne(reg, offset.toInt)

  override def exampleAnswerPart1: Long = 0
  override def solvePart1(lines: List[String]): Long =
    execute(lines.map(parse).toArray, mutable.Map("a" -> 0L, "b" -> 0L))("b")

  override def exampleAnswerPart2: Long = 0
  override def solvePart2(lines: List[String]): Long =
    execute(lines.map(parse).toArray, mutable.Map("a" -> 1L, "b" -> 0L))("b")

}

@main def solveDay23(args: String*): Unit =
  new Day23().solvePuzzles()
