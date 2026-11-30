package org.merlin.aoc
package year2017.day06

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
  val banks = input.integers
  Iterator
    .iterate((banks, Set.empty[Vector[Int]])): (banks, seen) =>
      val (amount, index) = banks.zipWithIndex.maxBy(_._1)
      val next            = Iterator
        .iterate((amount, index + 1, banks.updated(index, 0))): (amount, index, banks) =>
          (amount - 1, index + 1, banks.updatedWith(index % banks.size)(_ + 1))
        .findMap: (amount, index, banks) =>
          Option.when(amount == 0)(banks)
      (next, seen + banks)
    .countUntil: (banks, seen) =>
      seen(banks)
end part1

def part2(input: String): Long =
  val banks = input.integers
  Iterator
    .iterate((0, banks, Map.empty[Vector[Int], Int])): (count, banks, seen) =>
      val (amount, index) = banks.zipWithIndex.maxBy(_._1)
      val next            = Iterator
        .iterate((amount, index + 1, banks.updated(index, 0))): (amount, index, banks) =>
          (amount - 1, index + 1, banks.updatedWith(index % banks.size)(_ + 1))
        .findMap: (amount, index, banks) =>
          Option.when(amount == 0)(banks)
      (count + 1, next, seen + (banks -> count))
    .findMap: (count, banks, seen) =>
      seen.get(banks).map(count - _)
end part2
