package org.merlin.aoc
package year2017.day11

import lib.{*, given}
import Hex.*

@main def part1(): Unit =
  println((1, 0).move(N).move(S))
  println((1, 0).move(NE).move(SW))
  println((1, 0).move(SW).move(NE))
  println((1, 0).move(NW).move(SE))
  println((1, 0).move(SE).move(NW))
  println(part1(sample))
  println(part1(actual))

@main def part2(): Unit =
  println(part2(sample))
  println(part2(actual))

val sample: String = load("sample.txt")
val actual: String = load("actual.txt")

def part1(input: String): Long =
  val loc = input.commaSeparated.foldLeft(Origin): (loc, dir) =>
    loc.move(Hex.valueOf(dir.toUpperCase))
  shortestPath(Origin, _ == loc, loc => Hex.values.map(loc.move)).get.size - 1
end part1

def part2(input: String): Long =
  input.commaSeparated
    .foldLeft((Origin, 0)):
      case ((loc, max), dir) =>
        val next   = loc.move(Hex.valueOf(dir.toUpperCase))
        val (x, y) = (next.x.abs, next.y.abs)
        val d      = if next.y > 0 then 1 else 0
        (next, max.max(if (x + d) / 2 >= y then x else y + (x + 1 - d) / 2))
    ._2
end part2

enum Hex:
  case N, NE, S, SE, SW, NW

extension (self: Vec2)
  def move(h: Hex): Vec2 = h match
    case N  => self + (0, -1)
    case S  => self + (0, 1)
    case NE => self + (1, -(self.x & 1))
    case SE => self + (1, 1 - (self.x & 1))
    case NW => self + (-1, -(self.x & 1))
    case SW => self + (-1, 1 - (self.x & 1))
