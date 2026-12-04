package nl.njtromp.adventofcode

import scala.annotation.tailrec

class Day04 extends Puzzle[Long] {

  private def createInstructions(input: String): String =
    val colors = input.filterNot(_ == '?').toSet.mkString
    val target = input.replaceAll("\\?", "\\.")
    def matches(pattern: String): Boolean =
      val parts = target.sliding(pattern.length, pattern.length)
      parts.forall(part =>
        part.r.matches(pattern.take(part.length))
      )
    def createReplacements(length: Int): LazyList[String] =
      @tailrec
      def create(length: Int, replacements: LazyList[String]): LazyList[String] =
        if length == 0 then
          replacements
        else
          create(length - 1, colors.to(LazyList).flatMap(c => replacements.map(_ + c)))
      create(length, LazyList(""))
    @tailrec
    def replace(pattern: String, replacements: String): String =
      if replacements.isEmpty then
        pattern
      else
        replace(pattern.replaceFirst("\\?", replacements.head.toString), replacements.tail)
    @tailrec
    def createPattern(length: Int): String =
      val pattern = input.take(length)
      if matches(pattern) then
        pattern
      else if pattern.contains("?") then
        val replacements = createReplacements(pattern.count(_ == '?'))
        replacements.find(replacement =>
          val newPattern = replace(pattern, replacement)
          matches(newPattern)
        ) match {
          case None =>
            createPattern(length + 1)
          case Some(replacement) =>
            replace(pattern, replacement)
        }
      else
        createPattern(length + 1)
    createPattern(1)

  private def createInstructions2(target: String): Long =
    def combine(pattern: String, slide: String): String =
      pattern.zip(slide).map { case (p, s) => if p == '?' then s else p }.mkString
    def isMatch(pattern: String, slide: String): Boolean =
      pattern.zip(slide).forall { case (p, s) => p == '?' || p == s || s == '?'}
    (1 to target.length).find(length =>
      val pattern = combine("?" * length, target.take(length))
      target.sliding(length, length).forall(slide => isMatch(pattern.take(slide.length), slide))
    ).getOrElse(0)


  override def exampleAnswerPart1: Long = 2 + 3 + 2 + 5 + 4 + 1 + 1
  override def solvePart1(lines: List[String]): Long =
    lines.splitOnEmptyLines.head.map(createInstructions(_).length).sum

  override def exampleAnswerPart2: Long = 16
  override def solvePart2(lines: List[String]): Long =
    createInstructions2(lines.splitOnEmptyLines.last.mkString)

}

@main def solveDay04(args: String*): Unit =
  new Day04().solvePuzzles()
