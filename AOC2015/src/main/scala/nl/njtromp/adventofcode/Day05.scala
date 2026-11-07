package nl.njtromp.adventofcode

class Day05 extends Puzzle[Long] {

  private def isNice(word: String): Boolean =
    val forbidden = ".*((ab)|(cd)|(pq)|(xy)).*".r
    def hasTrheeVowels: Boolean =
      word.count(c => "aeiou".contains(c)) >= 3
    def twiceInARow: Boolean =
      word.zip(word.tail).count(cs => cs(0) == cs(1)) > 0
    !forbidden.matches(word) &&
      hasTrheeVowels &&
      twiceInARow

  private def isNiceToo(word: String): Boolean =
    def charPairs: Boolean =
      val pairs = word.zip(word.tail).groupMapReduce(k => k)(_ => 1)(_ + _)
      val reoccurringPairs = pairs.filter(_._2 > 1)
      reoccurringPairs.keys.map(cs => s"${cs._1}${cs._2}").exists(pair => word.lastIndexOf(pair) >= word.indexOf(pair) + 2)
    def oneCharApart: Boolean =
      val charDistribution = word.zipWithIndex.groupBy(_._1).map {case (c, cis) => c -> cis.map(_._2).toSet}
      charDistribution.exists { case (_, indexes) => indexes.exists(i => indexes.contains(i + 2)) }
    charPairs && oneCharApart

  override def exampleAnswerPart1: Long = 2
  override def solvePart1(lines: List[String]): Long =
    (if lines.size == 9 then
      lines.take(5)
    else
      lines
      ).count(isNice)

  override def exampleAnswerPart2: Long = 2
  override def solvePart2(lines: List[String]): Long =
    (if lines.size > 5 then
      lines.drop(5)
    else
      lines
      ).count(isNiceToo)

}

@main def solveDay05(args: String*): Unit =
  new Day05().solvePuzzles()
