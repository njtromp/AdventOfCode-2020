package nl.njtromp.adventofcode

import scala.util.chaining.scalaUtilChainingOps

class Day04 extends Puzzle[Long] {

  private type CharInfo = (char: Char, count: Int)
  private val ROOM_INFO = raw"(.+-)+(\d+)\[(.+)]".r

  private case class Room(name: String, id: Int, checksum: String) {
    def sorted(c1: CharInfo, c2: CharInfo): Boolean =
      if c1.count > c2.count then
        true
      else if c1.count == c2.count then
        c1.char < c2.char
      else
        false
    def isValid: Boolean =
      name
        .replaceAll("-", "")
        .groupMapReduce(c => c)(_ => 1)(_ + _)
        .toList
        .sortWith(sorted)
        .map(_._1)
        .take(checksum.length)
        .mkString == checksum
    def decrypt: String =
      def decrypt(char: Char): Char =
        if char == '-' then
          ' '
        else
          ('a' + (char - 'a' + (id % 26)) % 26).toChar
      name.map(decrypt)
  }

  override def exampleAnswerPart1: Long = 1514
  override def solvePart1(lines: List[String]): Long =
    lines.map {
        case ROOM_INFO(name, id, checksum) => Room(name, id.toInt, checksum)
      }
      .filter(_.isValid)
      .map(_.id)
      .sum

  override def exampleAnswerPart2: Long = 0
  override def solvePart2(lines: List[String]): Long =
    lines.map {
        case ROOM_INFO(name, id, checksum) => Room(name, id.toInt, checksum)
      }
      .filter(_.isValid)
      .find(_.decrypt.contains("north"))
      .map(_.id)
      .getOrElse(0)


}

@main def solveDay04(args: String*): Unit =
  new Day04().solvePuzzles()
