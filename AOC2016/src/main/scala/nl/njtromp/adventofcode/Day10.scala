package nl.njtromp.adventofcode

import scala.collection.mutable

class Day10 extends Puzzle[Long] {

  private val outputs: mutable.Map[Int, Output] = mutable.Map.empty[Int, Output].withDefault(id =>
    // This is strange, the 'withDefault' method should automatically add a new Output to the map
    // but that doesn't happen, hence this workaround
    outputs(id) = Output(Math.abs(id + 1))
    outputs(id)
  )
  private var targetIds = List.empty[(Int, Int)]
  private var targetBots = List.empty[Bot]

  private def clear(): Unit = outputs.clear()

  private case class Input(value: Int, id: Int)

  private class Output(id: Int) {
    val chips = mutable.Set.empty[Int]
    def addChip(chip: Int): Unit =
      chips.add(chip)
    override def toString: String = s"Output($id, ${chips.mkString("(", ", ", ")")})"
  }

  private case class Bot(id: Int, lowTarget: Int, highTarget: Int) extends Output(id) {
    outputs(id) = this
    def lowValue: Int =
      val value = chips.min
      chips.remove(value)
      value
    def highValue: Int =
      val value = chips.max
      chips.remove(value)
      value
    override def addChip(chip: Int): Unit =
      super.addChip(chip)
      if chips.size == 2 then
        if targetIds.contains((chips.min, chips.max)) then
          targetBots = this :: targetBots
        outputs(lowTarget).addChip(lowValue)
        outputs(highTarget).addChip(highValue)
    override def toString: String = s"Bot($id, ($lowTarget, $highTarget) -> ${chips.mkString("(", ", ", ")")})"
  }

  private def parse(line: String): Either[Input, Output] =
    line match {
      case s"value $value goes to bot $id" =>
        Left(Input(value.toInt, id.toInt))
      case s"bot $id gives low to $lowType $low and high to $highType $high" =>
        val lowId = if lowType == "bot" then low.toInt else -low.toInt - 1
        val highId = if highType == "bot" then high.toInt else -high.toInt - 1
        Right(Bot(id.toInt, lowId, highId))
    }

  private def process(inputs: List[Input], lowId: Int, highId: Int): Long =
    targetBots = List.empty[Bot]
    targetIds = List((lowId, highId))
    inputs.foreach(input =>
      outputs(input.id).addChip(input.value)
    )
    targetBots.head.id

  override def exampleAnswerPart1: Long = 2
  override def solvePart1(lines: List[String]): Long =
    clear()
    val (inputs, outputs) = lines.map(parse).foldLeft((List.empty[Input], List.empty[Output])) {
      case (inout, inOrOut) => inOrOut match {
        case Left(input) => (inout._1 :+ input, inout._2)
        case Right(output) => (inout._1, inout._2 :+ output)
      }
    }
    if lines.length < 10 then
      process(inputs, 2, 5)
    else
      process(inputs, 17, 61)

  override def exampleAnswerPart2: Long = 30
  override def solvePart2(lines: List[String]): Long =
    clear()
    val (inputs, outputs) = lines.map(parse).foldLeft((List.empty[Input], List.empty[Output])) {
      case (inout, inOrOut) => inOrOut match {
        case Left(input) => (inout._1 :+ input, inout._2)
        case Right(output) => (inout._1, inout._2 :+ output)
      }
    }
    if lines.length < 10 then
      process(inputs, 2, 5)
    else
      process(inputs, 17, 61)
    (0 to 2).map(o => this.outputs(-o - 1).chips.head).product

}

@main def solveDay10(args: String*): Unit =
  new Day10().solvePuzzles()
