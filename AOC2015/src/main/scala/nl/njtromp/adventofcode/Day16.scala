package nl.njtromp.adventofcode

class Day16 extends Puzzle[Long] {

  private type DNA = Map[String, Int]

  private case class Aunt(id: Int, dna: DNA) {
    val ranges = Map(
      "cats" -> ((a: Int, b: Int) => a < b),
      "trees" -> ((a: Int, b: Int) => a < b),
      "pomeranians" -> ((a: Int, b: Int) => a > b),
      "goldfish" -> ((a: Int, b: Int) => a > b)
    )
    def matchesWith(other: DNA): Boolean =
      dna.forall(dna => other.getOrElse(dna._1, -1) == dna._2)
    def matchesWithPartTwo(other: DNA): Boolean =
      dna.forall(dna =>
        if other.contains(dna._1) then
          ranges.getOrElse(dna._1, (a, b) => a == b).apply(other(dna._1), dna._2)
        else
          true
      )
  }

  private val DNA: DNA = Map(
    "goldfish" -> 5,
    "trees" -> 3,
    "akitas" -> 0,
    "children" -> 3,
    "cats" -> 7,
    "samoyeds" -> 2,
    "pomeranians" -> 3,
    "vizslas" -> 0,
    "cars" -> 2,
    "perfumes" -> 1
  )

  private def parse(line: String): Aunt =
    line match
      case s"Sue $id: $dna" =>
        Aunt(
          id.toInt,
          dna.split(",").map {
            case s"$dna: $nr" => dna.trim -> nr.toInt
          }.toMap
        )

  override def exampleAnswerPart1: Long = 1
  override def solvePart1(lines: List[String]): Long =
    val matchingAunties = lines.map(parse).filter(_.matchesWith(DNA))
    if matchingAunties.length == 1 then
      matchingAunties.head.id
    else
      -1

  override def exampleAnswerPart2: Long = 0
  override def solvePart2(lines: List[String]): Long =
    val matchingAunties = lines.map(parse).filter(_.matchesWithPartTwo(DNA))
    if matchingAunties.length == 1 then
      matchingAunties.head.id
    else
      0

}

@main def solveDay16(args: String*): Unit =
  new Day16().solvePuzzles()
