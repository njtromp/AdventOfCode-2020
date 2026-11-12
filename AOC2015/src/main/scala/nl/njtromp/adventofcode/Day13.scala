package nl.njtromp.adventofcode

class Day13 extends Puzzle[Long] {

  private def parse(line: String): (String, (String, Int)) =
    line match
      case s"$name would gain $happiness happiness units by sitting next to $neighbour." => (name, (neighbour, happiness.toInt))
      case s"$name would lose $happiness happiness units by sitting next to $neighbour." => (name, (neighbour, -happiness.toInt))

  private def happiness(seating: List[String], likes: Map[String, List[(String, Int)]]): Int =
    seating
      .indices
      .map(i =>
        val name = seating(i)
        val left = seating((i - 1 + seating.length) % seating.length)
        val right = seating((i + 1) % seating.length)
        likes(name).map(h => if h._1 == left || h._1 == right then h._2 else 0).sum
      ).sum

  override def exampleAnswerPart1: Long = 330
  override def solvePart1(lines: List[String]): Long =
    val likes = lines.map(parse).groupMap(_._1)(_._2)
    likes
      .keys
      .toList
      .permutations
      .map(happiness(_, likes))
      .max

  override def exampleAnswerPart2: Long = 286
  override def solvePart2(lines: List[String]): Long =
    val likes = lines.map(parse).groupMap(_._1)(_._2)
    val includingMe = likes.map {
      case (name, happiness) => (name, ("me", 0) :: happiness)
    } ++ Map("me" -> likes.keys.map((_, 0)).toList)
    includingMe
      .keys
      .toList
      .permutations
      .map(happiness(_, includingMe))
      .max

}

@main def solveDay13(args: String*): Unit =
  new Day13().solvePuzzles()
