package nl.njtromp.adventofcode

import scala.annotation.tailrec

class Day15 extends Puzzle[Long] {

  private case class Ingredient(name: String, capacity: Long, durability: Long, flavor: Long, texture: Long, calories: Long) {
    val spoons = Array(capacity, durability, flavor, texture, calories)
  }

  private def parse(line: String): Ingredient =
    line match
      case s"$name: capacity $capacity, durability $durability, flavor $flavor, texture $texture, calories $calories" =>
        Ingredient(name, capacity.toLong, durability.toLong, flavor.toLong, texture.toLong, calories.toLong)
        
  private def bake(ingredients: List[Ingredient], spoons: Array[Int]): Array[Long] =
    ingredients.zip(spoons).map {
      case (i, s) => i.spoons.map(_ * s)
    }.foldLeft(Array.fill(5)(0L)) {
      case (a, i) => a.zip(i).map(t => t._1 + t._2)
    }.map(Math.max(0L, _))

  private def bake(ingredients: List[Ingredient], totalSpoons: Int, f: Array[Long] => Boolean): Long =
    def generateSpoons(spoons: Int, bla: List[Int]): List[Array[Int]] =
      if spoons == 0 then
        List(bla.toArray)
      else
        (0 to totalSpoons).toList.flatMap(s => generateSpoons(spoons - 1, s :: bla))
    generateSpoons(ingredients.length, List.empty[Int]).filter(_.sum == totalSpoons)
      .map(bake(ingredients, _))
      .filter(f.apply)
      .map(_.take(4).product)
      .max

  override def exampleAnswerPart1: Long = 62842880L
  override def solvePart1(lines: List[String]): Long =
    bake(lines.map(parse), 100, _ => true)

  override def exampleAnswerPart2: Long = 57600000L
  override def solvePart2(lines: List[String]): Long =
    bake(lines.map(parse), 100, _.last == 500)

}

@main def solveDay15(args: String*): Unit =
  new Day15().solvePuzzles()
