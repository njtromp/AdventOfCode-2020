package nl.njtromp.adventofcode

class Day19 extends Puzzle[Long] {

  private def findUniqueMolecules(source: String, replacements: Map[String, List[String]]): Set[String] = {
    def replaceOneByOne(original: String, replacement: String, source: String): Set[String] =
      def replaceOneByOne(start: Int, source: String): Set[String] =
        val index = source.indexOf(original, start)
        if index >= 0 then
          val replaced = source.substring(0, index) + replacement + source.substring(index + original.length)
          Set(replaced) ++ replaceOneByOne(index + original.length, source)
        else
          Set.empty
      replaceOneByOne(0, source)
    replacements.toSeq.flatMap {
      case (original, replacements) => replacements.flatMap(replacement => replaceOneByOne(original, replacement, source))
    }.toSet
  }

  override def exampleAnswerPart1: Long = 4
  override def solvePart1(lines: List[String]): Long =
     splitOnEmptyLines(lines) match
       case lines :: source :: _ =>
         val replacements = lines.map {
           case s"$origineel => $replacement" => origineel.trim -> replacement.trim
         }.groupMapReduce(_._1)(v => List(v._2))(_ ++ _)
         findUniqueMolecules(source.head, replacements).size

  override def exampleAnswerPart2: Long = 0
  override def solvePart2(lines: List[String]): Long =
    -1

}

@main def solveDay19(args: String*): Unit =
  new Day19().solvePuzzles()
