package org.merlin.aoc
package year2017.day17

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
  val step = input.toInt
  Iterator
    .iterate((0, Map(0 -> 0))): (pos, ring) =>
      val next = Iterator.iterate(pos)(ring).nth(step)
      (pos + 1, ring + (next -> (pos + 1)) + ((pos + 1) -> ring(next)))
    .findMap: (pos, ring) =>
      Option.when(pos == 2017)(ring(2017))
end part1

def part2(input: String): Long =
  val step = input.toInt
  Iterator
    .iterate((0, 0, 0)): (pos, index, solution) =>
      val next = (index + step + 1) % (pos + 1)
      (pos + 1, next, if next == 0 then pos + 1 else solution)
    .nthMap(50_000_000)(_._3)
