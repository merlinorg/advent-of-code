package org.merlin.aoc
package year2018.day15

import lib.{*, given}

@main def part1(): Unit =
  println(part1(sample))
  println(part1(actual))

@main def part2(): Unit =
  println(part2(sample))
  println(part2(actual))

val sample: String = load("sample.txt")
val actual: String = load("actual.txt")

def part1(input: String): Long =
  val (walls, combatants) = input.parse
  val (round, outcome)    = battle(walls, combatants)
  round * outcome.values.sumMap(_.hp)
end part1

def part2(input: String): Long =
  val (walls, combatants) = input.parse
  val elves               = combatants.values.count(_.kind == 'E')
  linearSearch(4): ap =>
    val stronger         = combatants.view.mapValues(t => if t.kind == 'E' then t.copy(ap = ap) else t).toMap
    val (round, outcome) = battle(walls, stronger)
    Option.when(outcome.values.count(_.kind == 'E') == elves):
      round * outcome.values.sumMap(_.hp)
end part2

def battle(walls: Set[Vec2], combatants: Map[Vec2, Thing]): (Int, Map[Vec2, Thing]) =
  Iterator
    .iterate((0, List.empty[Vec2], combatants)): (round, order, state) =>
      extension (self: Vec2) def adj = self.neighbours.filter(v => !walls(v) && !state.contains(v))
      order match
        case Nil         => (round + 1, state.keys.toList.sortBy(_.swap), state)
        case pos :: tail =>
          state.get(pos) match
            case None        => (round, tail, state)
            case Some(thing) =>
              val enemies = state.filter(_._2.kind != thing.kind)
              val step    = if pos.neighbours.exists(enemies.contains) then pos
              else
                enemies.keySet
                  .flatMap(_.adj)
                  .flatMap: tgt =>
                    pos.adj.flatMap: src =>
                      shortestPath(src, _ == tgt, _.adj)
                  .minByOption: path =>
                    (path.size, path.last.swap, path.head.swap)
                  .cata(_.head, pos)
              val moved   = state - pos + (step -> thing)

              enemies
                .filter: (loc, _) =>
                  step.neighbours.contains(loc)
                .minByOption: (loc, enemy) =>
                  enemy.hp *: loc.swap
                .match
                  case Some((loc, enemy)) =>
                    val injured = enemy.copy(hp = enemy.hp - thing.ap)
                    if injured.hp > 0 then (round, tail, moved + (loc -> injured))
                    else (round, tail.filter(_ != loc), moved - loc)
                  case None               =>
                    (round, tail, moved)
              end match
      end match
    .findMap: (round, order, things) =>
      Option.when(things.values.map(_.kind).toSet.size == 1):
        (round - (if order.isEmpty then 0 else 1), things)

extension (self: String)
  def parse: (Set[Vec2], Map[Vec2, Thing]) =
    val walls  = self.linesv.gridIndices('#')
    val things = self.linesv.gridIterator.collectToMap:
      case (v, c: ('E' | 'G')) => v -> Thing(c, 3, 200)
    (walls, things)

case class Thing(kind: Char, ap: Int, hp: Int)
