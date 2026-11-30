package org.merlin.aoc
package year2017.day05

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
  val jumps = input.linesv.map(_.toInt)
  Iterator
    .iterate((0, jumps)): (index, jumps) =>
      (index + jumps(index), jumps.updatedWith(index)(_ + 1))
    .countUntil: (index, jumps) =>
      index < 0 || index >= jumps.size
end part1

def part2(input: String): Long =
  val jumps = input.linesv.map(_.toInt)
  Iterator
    .iterate((0, jumps)): (index, jumps) =>
      (index + jumps(index), jumps.updatedWith(index)(_ + (if jumps(index) >= 3 then -1 else 1)))
    .countUntil: (index, jumps) =>
      index < 0 || index >= jumps.size
end part2
