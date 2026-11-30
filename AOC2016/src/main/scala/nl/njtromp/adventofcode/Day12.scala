package nl.njtromp.adventofcode

import scala.annotation.tailrec
import scala.collection.mutable

class Day12 extends Puzzle[Long] {

  private abstract class Instruction {
    def execute(regs: mutable.Map[Char, Long]): Int
  }
  private case class Copy(source: String, reg: Char) extends Instruction {
    override def execute(regs: mutable.Map[Char, Long]): Int =
      if source.head.isLetter then
        regs(reg) = regs(source.head)
      else
        regs(reg) = source.toLong
      1
  }
  private case class Increase(reg: Char) extends Instruction {
    override def execute(regs: mutable.Map[Char, Long]): Int =
      regs(reg) = regs(reg) + 1
      1
  }
  private case class Decrease(reg: Char) extends Instruction {
    override def execute(regs: mutable.Map[Char, Long]): Int =
      regs(reg) = regs(reg) - 1
      1
  }
  private case class JumpNonZero(source: String, offset: Int) extends Instruction {
    override def execute(regs: mutable.Map[Char, Long]): Int =
      if source.head.isLetter then
        if regs(source.head) != 0 then
          offset
        else
          1
      else if source.toInt != 0 then
        offset
      else
        1
  }

  private def execute(instructions: Array[Instruction], regs: mutable.Map[Char, Long]): Int =
    @tailrec
    def execute(ip: Int): Int =
      if instructions.indices.contains(ip) then
        execute(ip + instructions(ip).execute(regs))
      else
        ip
    execute(0)

  private def parse(line: String): Instruction =
    line match {
      case s"cpy $regOrValue $reg" => Copy(regOrValue, reg.head)
      case s"inc $reg" => Increase(reg.head)
      case s"dec $reg" => Decrease(reg.head)
      case s"jnz $regOrValue $offset" => JumpNonZero(regOrValue, offset.toInt)
    }

  override def exampleAnswerPart1: Long = 42
  override def solvePart1(lines: List[String]): Long =
    val regs = mutable.Map.empty[Char, Long].withDefault(_ => 0)
    execute(lines.map(parse).toArray, regs)
    regs('a')

  override def exampleAnswerPart2: Long = 42
  override def solvePart2(lines: List[String]): Long =
    val regs = mutable.Map.empty[Char, Long].withDefault(_ => 0)
    regs('c') = 1
    execute(lines.map(parse).toArray, regs)
    regs('a')

}

@main def solveDay12(args: String*): Unit =
  new Day12().solvePuzzles()
