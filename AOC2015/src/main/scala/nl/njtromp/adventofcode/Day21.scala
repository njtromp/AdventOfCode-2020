package nl.njtromp.adventofcode

import scala.annotation.tailrec
import scala.util.chaining.scalaUtilChainingOps

class Day21 extends Puzzle[Long] {

  private case class Item(name: String, costs: Int, damage: Int, armor: Int)
  private case class Warrior(name: String, hitPoints: Int, damage: Int, armor: Int) {
    def takeDamage(damage: Int): Warrior =
      Warrior(name, hitPoints - Math.max(1, damage - armor), this.damage, armor)
  }

  private val weapons = List(
    Item("Dagger", 8, 4, 0),
    Item("Shortsword", 10, 5, 0),
    Item("Warhammer", 25, 6, 0),
    Item("Longsword", 40, 7, 0),
    Item("Greataxe", 74, 8, 0)
  )

  private val armor = List(
    Item("Dummy", 0, 0, 0),
    Item("Leather", 13, 0, 1),
    Item("Chainmail", 31, 0, 2),
    Item("Splintmail", 53, 0, 3),
    Item("Bandedmail", 75, 0, 4),
    Item("Platemail", 102, 0, 5)
  )

  private val rings = List(
    Item("Dummy 1", 0, 0, 0),
    Item("Dummy 2", 0, 0, 0),
    Item("Damage +1", 25, 1, 0),
    Item("Damage +2", 50, 2, 0),
    Item("Damage +3", 100, 3, 0),
    Item("Defense +1", 20, 0, 1),
    Item("Defense +2", 40, 0, 2),
    Item("Defense +3", 80, 0, 3)
  ).permutations.map(_.take(2).toSet).toSet.map(_.toList).toList

  private def equipmentLists: List[List[Item]] =
    weapons.flatMap(w  =>
      armor.flatMap(a =>
        rings.map(w :: a :: _)
      )
    )

  private def combineEquipment(items: List[Item]): (costs: Int, damage: Int, armor: Int) =
    items.foldLeft((0, 0, 0)) {
      case (a, i) => (a._1 + i.costs, a._2 + i.damage, a._3 + i.armor)
    }

  @tailrec
  private def fight(player: Warrior, opponent: Warrior): Warrior =
    if player.hitPoints <= 0 then
      opponent
    else
      fight(opponent.takeDamage(player.damage), player)

  private def parse(line: String): (hitPoints: Int, damage: Int, armor: Int) =
    line match
      case s"Hit Points: $hitPoints" => (hitPoints.toInt, 0, 0)
      case s"Damage: $damage" => (0, damage.toInt, 0)
      case s"Armor: $armor" => (0, 0, armor.toInt)

  override def exampleAnswerPart1: Long = 65
  override def solvePart1(lines: List[String]): Long =
    val bossStats = lines.map(parse).foldLeft((hitPoints = 0, damage = 0, armor = 0)){
      case (a, l) => (a.hitPoints + l.hitPoints, a.damage + l.damage, a.armor + l.armor)
    }
    val boss = Warrior("Boss", bossStats.hitPoints, bossStats.damage, bossStats.armor)
    val equipment = equipmentLists.filter(equipment =>
      val playerStats = combineEquipment(equipment)
      val player = Warrior("Player", if boss.hitPoints == 12 then 8 else 100, playerStats.damage, playerStats.armor)
      fight(player, boss).name == "Player"
    )
      .minBy(combineEquipment(_).costs)
    combineEquipment(equipment).costs

  override def exampleAnswerPart2: Long = 188
  override def solvePart2(lines: List[String]): Long =
    val bossStats = lines.map(parse).foldLeft((hitPoints = 0, damage = 0, armor = 0)) {
      case (a, l) => (a.hitPoints + l.hitPoints, a.damage + l.damage, a.armor + l.armor)
    }
    val boss = Warrior("Boss", bossStats.hitPoints, bossStats.damage, bossStats.armor)
    val equipment = equipmentLists.filter(equipment =>
        val playerStats = combineEquipment(equipment)
        val player = Warrior("Player", if boss.hitPoints == 12 then 8 else 100, playerStats.damage, playerStats.armor)
        fight(player, boss).name == "Boss"
      )
      .maxBy(combineEquipment(_).costs)
    combineEquipment(equipment).costs

}

@main def solveDay21(args: String*): Unit =
  new Day21().solvePuzzles()
