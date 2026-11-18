package org.merlin.aoc
package year2018.day01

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
  input.longs.sum

def part2(input: String): Long =
  Iterator
    .repeat(input.longs)
    .scanLeft(0L -> Set.empty[Long]):
      case ((frequency, seen), next) =>
        (frequency + next, seen + frequency)
    .findMap: (frequency, seen) =>
      Option.when(seen(frequency))(frequency)
