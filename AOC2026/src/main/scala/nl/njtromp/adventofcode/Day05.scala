package nl.njtromp.adventofcode

import scala.annotation.tailrec

class Day05 extends Puzzle[Long] {

  private abstract class Button {
    def press(number: String): String
  }
  private case class AddDigit(digit: Char) extends Button {
    def press(number: String): String =
      number + digit
  }
  private case class Multiply(multiplier: Int) extends Button {
    def press(number: String): String =
      (number.toLong * multiplier).toString
  }
  private case class Divide(divider: Int) extends Button {
    def press(number: String): String =
      (number.toLong / divider).toString
  }
  private case class Replace(original: Char, replacement: Char) extends Button {
    def press(number: String): String =
      number.replace(original, replacement)
  }
  private case class Octal() extends Button {
    def press(number: String): String =
      number.toInt.toOctalString
  }
  private case class Backspace() extends Button {
    def press(number: String): String =
      if number.length > 1 then number.dropRight(1) else "0"
  }

  private def generatePresses(buttons: List[Button], length: Int): Set[Long] =
    @tailrec
    def generate(numbers: Set[String], length: Int): Set[String] =
      if length == 0 then
        numbers
      else
        val newNumbers = numbers
          .flatMap(number => buttons.map(button => button.press(number)))
          .diff(numbers)
        generate(numbers ++ newNumbers, length - 1)
    generate(Set("0"), length).map(_.toLong)

  private def generateNumbers(buttons: List[Button]): Set[Long] =
    @tailrec
    def generate(numbers: Set[String]): Set[String] =
      val newNumbers = numbers
        .flatMap(number => buttons.map(button => button.press(number)))
        .filter(_.length <= 4)
        .diff(numbers)
      if newNumbers.isEmpty then
        numbers
      else
        generate(numbers ++ newNumbers)
    generate(Set("0")).map(_.toLong)

  private def parse(line: String): Button =
    line match {
      case "[oct]" => Octal()
      case "[bksp]" => Backspace()
      case s"[*$multiplier]" => Multiply(multiplier.toInt)
      case s"[/$divider]" => Divide(divider.toInt)
      case s"[$original->$replacement]" => Replace(original.head, replacement.head)
      case s"[$digit]" => AddDigit(digit.head)
    }

  override def exampleAnswerPart1: Long = 4268
  override def solvePart1(lines: List[String]): Long =
    val buttons = lines.head.split(" ").toList.map(parse)
    generatePresses(buttons, 3).sum

  override def exampleAnswerPart2: Long = 35332647
  override def solvePart2(lines: List[String]): Long =
    val buttons = lines.head.split(" ").toList.map(parse)
    generateNumbers(buttons).sum

}

@main def solveDay05(args: String*): Unit =
  new Day05().solvePuzzles()
