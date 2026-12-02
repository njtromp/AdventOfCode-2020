package nl.njtromp.adventofcode

import scala.annotation.tailrec

class Day16 extends Puzzle[String] {

  @tailrec
  private def createData(data: String, diskSize: Int): String =
    if data.length >= diskSize then
      data.take(diskSize)
    else
      createData(data + "0" + data.reverse.map(c =>  if c == '1' then '0' else '1'), diskSize)

  @tailrec
  private def createChecksum(checksum: String): String =
    if checksum.length % 2 == 1 then
      checksum
    else
      createChecksum(checksum.sliding(2, 2).map(d => if d.head == d.last then '1' else '0').mkString)

  override def exampleAnswerPart1: String = "01100"
  override def solvePart1(lines: List[String]): String =
    val initialState = lines.head
    if initialState.length < 10 then
      createChecksum(createData(initialState, 20))
    else
      createChecksum(createData(initialState, 272))

  override def exampleAnswerPart2: String = "01100"
  override def solvePart2(lines: List[String]): String =
    val initialState = lines.head
    if initialState.length < 10 then
      createChecksum(createData(initialState, 20))
    else
      createChecksum(createData(initialState, 35651584))

}

@main def solveDay16(args: String*): Unit =
  new Day16().solvePuzzles()
