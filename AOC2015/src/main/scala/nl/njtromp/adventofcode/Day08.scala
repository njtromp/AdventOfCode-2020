package nl.njtromp.adventofcode

class Day08 extends Puzzle[Long] {

  private def unescape(line: String): String = {
    def parseBackSlash(line: String): String =
      if line.isEmpty then
        ""
      else
        val tail = line.tail
        line.head match
          case '\\' => tail.head match
            case 'x' => Integer.parseInt(tail.tail.take(2), 16).toChar  + parseBackSlash(tail.drop(3))
            case default => tail.head + parseBackSlash(tail.tail)
          case default => line.head + parseBackSlash(tail)
    line match
      case s"\"$text\"" => parseBackSlash(text)
  }

  private def escape(line: String): String =
    if line.isEmpty then
      ""
    else
      line.head match
        case '"' => "\\\"" + escape(line.tail)
        case '\\' => "\\\\" + escape(line.tail)
        case default => line.head + escape(line.tail)

  override def exampleAnswerPart1: Long = 12
  override def solvePart1(lines: List[String]): Long =
    lines
      .map(line => line.length - unescape(line).length)
      .sum

  override def exampleAnswerPart2: Long = 19
  override def solvePart2(lines: List[String]): Long =
    lines
      .map(line => s"\"${escape(line)}\"".length - line.length)
      .sum

}

@main def solveDay08(args: String*): Unit =
  new Day08().solvePuzzles()
