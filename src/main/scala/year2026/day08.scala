package org.merlin.aoc
package year2026.day08

import lib.{*, given}

@main def part1(): Unit =
  println(part1(sample))
  println(part1(actual))

@main def part2(): Unit =
  println(part2(sample))
  println(part2(actual))

val sample: String = load("sample.txt")
val actual: String = load("actual.txt")

def part1(input: String): String =
  val (seed, start, len) = input.parse
  solve(seed, start, len)
end part1

def solve(seed: String, start: Int, len: Int): String =
  Iterator
    .iterate((seed, 1)): (seed, iter) =>
      (seed ++ seed.slice(iter - 1, iter + iter - 1).reverse, iter + 1)
    .findMap: (seed, _) =>
      Option.when(seed.length >= start + len):
        seed.slice(start - 1, start + len - 1)

def part2(input: String): String =
  val (seed, start, len) = input.parse
  val offset             = 100_000_000_000_000L

  (start + offset until start + offset + len)
    .foldLeft(""): (acc, index) =>
      Iterator
        .iterate(index): index =>
          (1L to Int.MaxValue).findMap: iter =>
            val length = seed.length + (iter * (iter - 1L)) / 2
            Option.when(length + iter >= index):
              length + iter * 2 - index
        .findMap: index =>
          Option.when(index < 1_000): // arbitrary
            acc + solve(seed, index.toInt, 1)
end part2

extension (self: String)
  def parse: (String, Int, Int) =
    val v = self.linesv
    (v(0).drop(6), v(1).integers.head, v(2).integers.head)
