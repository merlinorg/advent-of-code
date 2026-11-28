package org.merlin.aoc
package year2018.day12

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
  val (live, spread) = input.parse
  Iterator
    .iterate(live): live =>
      (live.min - 2 to live.max + 2)
        .filter: index =>
          spread((0 to 4).filter(i => live(index + i - 2)).toSet)
        .toSet
    .nth(20)
    .sum
end part1

def part2(input: String): Long =
  val (live, spread) = input.parse
  Iterator
    .iterate((0, 0, live)): (gen, base, live) =>
      val next = (live.min - 2 to live.max + 2)
        .filter: index =>
          spread((0 to 4).filter(i => live(index + i - 2)).toSet)
        .toSet
      val min  = next.min
      (gen + 1, base + min, next.map(_ - min))
    .slidingPairs
    .findMap:
      case ((gen, base0, live0), (_, base1, live1)) =>
        Option.when(live0 == live1):
          val base = base0 + (50_000_000_000L - gen) * (base1 - base0)
          live1.map(_ + base).sum
end part2

extension (self: String)
  def parse: (Set[Int], Set[Set[Int]]) =
    val (init, tail)           = self.linesv.split1
    val s"initial state: $str" = init.runtimeChecked
    val spread                 = tail.collect:
      case s"$str => #" => str.findIndices('#').toSet
    (str.findIndices('#').toSet, spread.toSet)
