package org.merlin.aoc
package year2018.day09

import lib.{*, given}
import lib.map.*

@main def part1(): Unit =
  println(part1(sample))
  println(part1(actual))

@main def part2(): Unit =
  println(part2(sample))
  println(part2(actual))

val sample: String = load("sample.txt")
val actual: String = load("actual.txt")

def part1(input: String): Long =
  val (players, count) = input.parse
  solve(players, count)
end part1

def part2(input: String): Long =
  val (players, count) = input.parse
  solve(players, count * 100)
end part2

def solve(players: Int, count: Int) =
  val scores = Iterator
    .iterate((1, 0, Map(0 -> 0), Map(0 -> 0), Map.empty[Int, Long])): (marble, position, succ, pred, scores) =>
      val player = marble % players
      if marble % 23 != 0 then
        val s1 = succ(position)
        val s2 = succ(s1)
        (marble + 1, marble, succ + (s1 -> marble) + (marble -> s2), pred + (marble -> s1) + (s2 -> marble), scores)
      else
        val r6 = pred(pred(pred(pred(pred(pred(position))))))
        val r7 = pred(r6)
        val r8 = pred(r7)
        (marble + 1, r6, succ - r7 + (r8 -> r6), pred - r7 + (r6 -> r8), scores.plus(marble % players, marble + r7))
    .nth(count + 1)
    .last
  scores.values.max
end solve

extension (self: String)
  def parse: (players: Int, last: Int) =
    val s"${I(players)} players; last marble is worth ${I(last)} points" = self.runtimeChecked
    (players, last)
