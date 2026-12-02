package org.merlin.aoc
package year2017.day13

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
  hits(input.parse, 0).sumMap: (depth, range) =>
    depth * range

def part2(input: String): Long =
  val fw = input.parse
  linearSearch(0): delay =>
    Option.when(hits(fw, delay).isEmpty)(delay)

def hits(fw: Vector[(Int, Int)], delay: Int): Vector[(Int, Int)] =
  fw.filter: (depth, range) =>
    (delay + depth) % (range + range - 2) == 0

extension (self: String)
  def parse: Vector[(Int, Int)] =
    self.linesv.collect:
      case s"${I(i)}: ${I(j)}" => (i, j)
