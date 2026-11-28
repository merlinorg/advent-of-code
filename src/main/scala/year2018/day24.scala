package org.merlin.aoc
package year2018.day24

import lib.{*, given}

@main def part1(): Unit =
  println(part1(sample))
  println(part1(actual))

@main def part2(): Unit =
  println(part2(sample))
  println(part2(actual))

val sample: String = load("sample.txt")
val actual: String = load("actual.txt")

def part1(input: String): Int =
  input.parse.fight.sumMap(_.units)
end part1

def part2(input: String): Int =
  val groups = input.parse
  binarySearch(1): boost =>
    val boosted = groups.map: group =>
      if group.infection then group else group.copy(attack = group.attack + boost)
    val result  = boosted.fight
    Option.unless(result.headOption.forall(_.infection)):
      result.sumMap(_.units)
end part2

extension (self: Vector[Group])
  def fight: Vector[Group] =
    Iterator
      .iterate(self): groups =>
        val targets = groups.zipWithIndex
          .sortBy: (g, _) =>
            (-g.effectivePower, -g.initiative)
          .foldLeft(Map.empty[Int, Int]):
            case (map, (g, i)) =>
              groups.zipWithIndex
                .filter: (d, _) =>
                  (d.infection != g.infection) && (g.damageTo(d) > 0)
                .filterNot: (_, j) =>
                  map.values.exists(_ == j)
                .sortBy: (d, _) =>
                  (-g.damageTo(d), -d.effectivePower, -d.initiative)
                .headOption
                .match
                  case None         => map
                  case Some((_, j)) => map + (i -> j)
        val result  = targets.toVector
          .sortBy: (attacker, _) =>
            -groups(attacker).initiative
          .foldLeft(groups):
            case (groups, (attacker, defender)) =>
              val damage = groups(attacker).damageTo(groups(defender)) max 0
              groups.updatedWith(defender): group =>
                group.copy(units = group.units - damage / group.hp)
          .filter(_.units > 0)
        if result == groups then Vector.empty else result
      .findMap: groups =>
        Option.when(groups.map(_.infection).toSet.size < 2)(groups)
end extension

extension (self: String)
  def parse: Vector[Group] =
    self.linesv.bichunk.bimap(_.tail.map(_.parseGroup(false)), _.tail.map(_.parseGroup(true))).toList.toVector.flatten

  def parseGroup(infection: Boolean): Group = self match
    case s"${I(count)} units each with ${I(hp)} hit points${clause} with an attack that does ${I(attack)} ${kind} damage at initiative ${I(initiative)}" =>
      val weakTo   = "(?<=weak to )([^);]*)".r.findFirstIn(clause).toSet.flatMap(_.commaSeparated).map(_.trim)
      val immuneTo = "(?<=immune to )([^);]*)".r.findFirstIn(clause).toSet.flatMap(_.commaSeparated).map(_.trim)
      Group(infection, count, hp, weakTo, immuneTo, attack, kind, initiative)

case class Group(
  infection: Boolean,
  units: Int,
  hp: Int,
  weakTo: Set[String],
  immuneTo: Set[String],
  attack: Int,
  kind: String,
  initiative: Int,
):
  def effectivePower: Int     = units * attack
  def damageTo(d: Group): Int =
    effectivePower * (if d.immuneTo(kind) then 0 else if d.weakTo(kind) then 2 else 1)
end Group
