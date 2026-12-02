package org.merlin.aoc
package year2017.day15

import lib.{*, given}

@main def part1(): Unit =
  println(part1(sample))
  println(part1(actual))

@main def part2(): Unit =
  println(part2(sample))
  println(part2(actual))

val sample: String = load("sample.txt")
val actual: String = load("actual.txt")

val (facA, facB) = (16807L, 48271L)

def part1(input: String): Long =
  val (genA, genB) = input.longs.head2
  generator(genA, facA)
    .zip(generator(genB, facB))
    .take(40_000_000)
    .count: (a, b) =>
      (a & 65535) == (b & 65535)

def part2(input: String): Long =
  val (genA, genB) = input.longs.head2
  generator(genA, facA)
    .filter(_ % 4 == 0)
    .zip(generator(genB, facB).filter(_ % 8 == 0))
    .take(5_000_000)
    .count: (a, b) =>
      (a & 65535) == (b & 65535)

def generator(gen: Long, fac: Long): Iterator[Long] =
  Iterator.iterate(gen): g =>
    (g * fac) % 2147483647L
