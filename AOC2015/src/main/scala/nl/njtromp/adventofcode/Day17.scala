package nl.njtromp.adventofcode

class Day17 extends Puzzle[Long] {

  private case class Container(id: Int, volume: Int)

  private def totalVolume(containers: List[Container]): Long =
    containers.map(_.volume).sum

  private def fillWithEggnog(containers: List[Container], eggnog: Int): List[List[Container]] =
    def fillWithEggnog(used: List[Container], containers: List[Container]): List[List[Container]] =
      if totalVolume(used) == eggnog then
        List(used)
      else
        containers match
          case head :: Nil => fillWithEggnog(head :: used, List.empty)
          case head :: tail => if totalVolume(used) + head.volume <= eggnog then
            fillWithEggnog(head :: used, tail) ++ fillWithEggnog(used, tail)
            else
              fillWithEggnog(used, tail)
          case default => List.empty
    fillWithEggnog(List.empty, containers)

  override def exampleAnswerPart1: Long = 4
  override def solvePart1(lines: List[String]): Long =
    val containers = lines.zipWithIndex.map(l => Container(l._2, l._1.toInt))
    if containers.length == 5 then
      fillWithEggnog(containers, 25).size
    else
      fillWithEggnog(containers, 150).size

  override def exampleAnswerPart2: Long = 3
  override def solvePart2(lines: List[String]): Long =
    val containers = lines.zipWithIndex.map(l => Container(l._2, l._1.toInt))
    val combinations = if containers.length == 5 then
      fillWithEggnog(containers, 25).sortBy(_.size)
    else
      fillWithEggnog(containers, 150).sortBy(_.size)
    combinations.takeWhile(_.size == combinations.head.size).size

}

@main def solveDay17(args: String*): Unit =
  new Day17().solvePuzzles()
