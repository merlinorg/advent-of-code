package org.merlin.aoc
package year2018.day22

import lib.{*, given}
import lib.memo.*
import lib.queue.*

@main def part1(): Unit =
  println(part1(sample))
  println(part1(actual))

@main def part2(): Unit =
  println(part2(sample))
  println(part2(actual))

val sample: String = load("sample.txt")
val actual: String = load("actual.txt")

def part1(input: String): Int =
  val (t, risk) = input.parse
  (0 to t.x).cross(0 to t.y).sumMap(risk)
end part1

def part2(input: String): Int =
  val (t, risk) = input.parse
  PriorityQueue.unfold((0, Origin, Torch)): (minutes, pos, equipment) =>
    val moves  = pos.neighbours
      .filter: pos =>
        pos.x >= 0 && pos.y >= 0 && equipment != risk(pos)
      .map: pos =>
        (minutes + 1, pos, equipment)
    val equips = (0 to 2)
      .filter: eqp =>
        eqp != equipment && eqp != risk(pos)
      .map: eqp =>
        (minutes + 7, pos, eqp)
    Either.when(pos == t && equipment == Torch)(minutes)(moves ++ equips)
end part2

extension (self: String)
  def parse: (Vec2, Vec2 => Int) =
    val i          = self.integers
    val (depth, t) = (i(0), (i(1), i(2)))
    val geologic   = Memoize[Vec2, Long]:
      case (v, _) if v == t || v == Origin => 0
      case ((x, 0), _)                     => x * 16807L
      case ((0, y), _)                     => y * 48271L
      case ((x, y), geologic)              =>
        ((geologic((x - 1, y)) + depth) % 20183) * ((geologic((x, y - 1)) + depth) % 20183)
    (t, (v2: Vec2) => (((geologic(v2) + depth) % 20183) % 3).toInt)
end extension

type Explorer = (Int, Vec2, Int)

given Priority[Explorer] =
  Priority.least(_.head, _.tail)

val Rocky  = 0
val Wet    = 1
val Narrow = 2

val Neither  = 0
val Torch    = 1
val Climbing = 2
