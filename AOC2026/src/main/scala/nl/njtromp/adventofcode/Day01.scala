package nl.njtromp.adventofcode

class Day01 extends Puzzle[Long] {

  override def exampleAnswerPart1: Long = 186276
  override def solvePart1(lines: List[String]): Long =
    lines.map(_.toInt).groupMapReduce(k => k)(_ => 1)(_ + _).toList.sortBy(-_._2).take(3).map(_._1).product


  override def exampleAnswerPart2: Long = 193050
  override def solvePart2(lines: List[String]): Long =
    lines.map(_.toInt).groupMapReduce(k => k)(_ => 1)(_ + _).toList.sortBy(_._2).take(3).map(_._1).product

}

@main def solveDay01(args: String*): Unit =
  new Day01().solvePuzzles()
