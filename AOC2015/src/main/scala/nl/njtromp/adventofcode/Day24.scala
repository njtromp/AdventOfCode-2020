package nl.njtromp.adventofcode

class Day24 extends Puzzle[Long] {

  private def fillCompartment(weights: List[Long], compartmentWeight: Long): Option[List[Long]] =
    def fillCompartment(used: List[Long], weights: List[Long]): List[List[Long]] =
      if used.sum == compartmentWeight then
        List(used)
      else
        weights match
          case head :: Nil => fillCompartment(head :: used, List.empty)
          case head :: tail =>
            if used.sum + head <= compartmentWeight then
              fillCompartment(head :: used, tail) ++ fillCompartment(used, tail)
            else
              fillCompartment(used, tail)
          case default => List.empty
    val fillings = fillCompartment(List.empty, weights)
    val smallest = fillings.map(_.size).min
    val passengerPackages = fillings.filter(_.size == smallest).sortBy(_.product)
    passengerPackages.find(c1 => fillings.exists(c2 => c1.intersect(c2).isEmpty && fillings.exists(c3 => c1.union(c2).intersect(c3).isEmpty)))

  private def dividePackages(weights: List[Long]): Option[List[Long]] =
    fillCompartment(weights, weights.sum / 3)

  private def fillCompartment2(weights: List[Long], compartmentWeight: Long): Option[List[Long]] =
    def fillCompartment(used: List[Long], weights: List[Long]): List[List[Long]] =
      if used.sum == compartmentWeight then
        List(used)
      else
        weights match
          case head :: Nil => fillCompartment(head :: used, List.empty)
          case head :: tail =>
            if used.sum + head <= compartmentWeight then
              fillCompartment(head :: used, tail) ++ fillCompartment(used, tail)
            else
              fillCompartment(used, tail)
          case default => List.empty
    val fillings = fillCompartment(List.empty, weights)
    val smallest = fillings.map(_.size).min
    val passengerPackages = fillings.filter(_.size == smallest).sortBy(_.product)
    passengerPackages.find(c1 =>
      fillings.exists(c2 => c1.intersect(c2).isEmpty && fillings.exists(c3 => c1.union(c2).intersect(c3).isEmpty && fillings.exists(c4 => c1.union(c2).union(c3).intersect(c4).isEmpty)))
    )

  private def dividePackages2(weights: List[Long]): Option[List[Long]] =
    fillCompartment2(weights, weights.sum / 4)

  override def exampleAnswerPart1: Long = 99
  override def solvePart1(lines: List[String]): Long =
    dividePackages(lines.map(_.toLong)) match
      case Some(v) => v.product

  override def exampleAnswerPart2: Long = 44
  override def solvePart2(lines: List[String]): Long =
    dividePackages2(lines.map(_.toLong)) match
      case Some(v) => v.product

}

@main def solveDay24(args: String*): Unit =
  new Day24().solvePuzzles()
