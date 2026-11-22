package nl.njtromp.adventofcode

class Day06 extends Puzzle[String] {

  override def exampleAnswerPart1: String = "easter"
  override def solvePart1(lines: List[String]): String =
    lines
      .head
      .indices
      .map(i =>
        lines
          .map(_(i))
          .groupMapReduce(k => k)(_ => 1)(_ + _)
          .toList
          .minBy(-_._2)._1
      ).mkString

  override def exampleAnswerPart2: String = "advent"
  override def solvePart2(lines: List[String]): String =
    lines
      .head
      .indices
      .map(i =>
        lines
          .map(_(i))
          .groupMapReduce(k => k)(_ => 1)(_ + _)
          .toList
          .minBy(_._2)._1
      ).mkString

}

@main def solveDay06(args: String*): Unit =
  new Day06().solvePuzzles()
