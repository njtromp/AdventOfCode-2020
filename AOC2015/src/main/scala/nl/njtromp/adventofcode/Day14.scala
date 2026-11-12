package nl.njtromp.adventofcode

import scala.collection.mutable

class Day14 extends Puzzle[Long] {

  private case class Reindeer(name: String, speed: Int, running: Int, rest: Int) {
    def run(time: Int): Int =
      val cycleTime = running + rest
      val cycles = time / cycleTime
      val partialDistance = if time % cycleTime > running then
        speed * running
      else
        speed * (time % cycleTime)
      speed * running * cycles + partialDistance
  }

  private def run(reindeer: List[Reindeer], time: Int): Int =
    reindeer.map(_.run(time)).max

  private def score(reindeer: List[Reindeer], time: Int): Int =
    val distancePerReindeer = mutable.Map.empty[Reindeer, Int]
    (1 to time).foreach(t =>
      val distances = reindeer.map(r => (r, r.run(t)))
      val bestDistance = distances.maxBy(_._2)._2
      distances
        .filter(_._2 == bestDistance)
        .foreach(r => distancePerReindeer(r._1) = distancePerReindeer.getOrElse(r._1, 0) + 1)
    )
    distancePerReindeer.maxBy(_._2)._2


  override def exampleAnswerPart1: Long = 1120
  override def solvePart1(lines: List[String]): Long =
    val reindeer = lines.map {
      case s"$name can fly $speed km/s for $running seconds, but then must rest for $rest seconds." => Reindeer(name, speed.toInt, running.toInt, rest.toInt)
    }
    if reindeer.length == 2 then
      run(reindeer, 1000)
    else
      run(reindeer, 2503)

  override def exampleAnswerPart2: Long = 689
  override def solvePart2(lines: List[String]): Long =
    val reindeer = lines.map {
      case s"$name can fly $speed km/s for $running seconds, but then must rest for $rest seconds." => Reindeer(name, speed.toInt, running.toInt, rest.toInt)
    }
    if reindeer.length == 2 then
      score(reindeer, 1000)
    else
      score(reindeer, 2503)

}

@main def solveDay14(args: String*): Unit =
  new Day14().solvePuzzles()
