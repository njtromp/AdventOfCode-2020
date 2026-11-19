package nl.njtromp.adventofcode

import scala.collection.mutable

class Day01 extends Puzzle[Long] {

  private type Pos = (x: Int, y: Int)

  private abstract class Instruction {
    def rotate(direction: Char): Instruction
    def moveForward(steps: Int, pos: Pos): Pos
  }

  private class North extends Instruction {
    override def moveForward(steps: Int, pos: Pos): Pos = (pos.x, pos.y + steps)
    override def rotate(direction: Char): Instruction =
      if direction == 'L' then West() else East()
  }

  private class East extends Instruction {
    override def moveForward(steps: Int, pos: Pos): Pos = (pos.x + steps, pos.y)
    override def rotate(direction: Char): Instruction =
      if direction == 'L' then North() else South()
  }

  private class South extends Instruction {
    override def moveForward(steps: Int, pos: Pos): Pos = (pos.x, pos.y - steps)
    override def rotate(direction: Char): Instruction =
      if direction == 'L' then East() else West()
  }

  private class West extends Instruction {
    override def moveForward(steps: Int, pos: Pos): Pos = (pos.x - steps, pos.y)
    override def rotate(direction: Char): Instruction =
      if direction == 'L' then South() else North()
  }

  private def followInstructions(instructions: String): Pos =
    val start: (Instruction, Pos) = (North(), (0, 0))
    instructions.split(',').map(_.trim).foldLeft(start){
      case (acc, instruction) =>
        val (facing, pos) = acc
        val newFacing = facing.rotate(instruction.head)
        (newFacing, newFacing.moveForward(instruction.tail.toInt, pos))
    }._2

  private def followInstructions2(line: String): Pos =
    val visited = mutable.Set.empty[Pos]
    val instructions = line.split(',').map(_.trim).toArray
    var facing: Instruction = North()
    var pos: Pos = (0, 0)
    var i = 0
    while !visited.contains(pos) do
      facing = facing.rotate(instructions(i).head)
      var steps = instructions(i).tail.toInt
      while !visited.contains(pos) && steps > 0 do
        visited += pos
        pos = facing.moveForward(1, pos)
        steps = steps - 1
      i = (i + 1) % instructions.length
    pos

  override def exampleAnswerPart1: Long = 19
  override def solvePart1(lines: List[String]): Long =
    (if lines.length == 4 then lines.take(3) else lines).map(l =>
      val pos = followInstructions(l)
      Math.abs(pos.x) + Math.abs(pos.y)
    ).sum

  override def exampleAnswerPart2: Long = 4
  override def solvePart2(lines: List[String]): Long =
    (if lines.length == 4 then lines.drop(3) else lines).map(l =>
      val pos = followInstructions2(l)
      Math.abs(pos.x) + Math.abs(pos.y)
    ).sum

}

@main def solveDay01(args: String*): Unit =
  new Day01().solvePuzzles()
