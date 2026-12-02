package org.merlin.aoc
package year2017.day07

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
  val map = input.parse
  map.keys
    .findFirst: s =>
      !map.values.exists(v => v._2(s))
end part1

def part2(input: String): Long =
  val map                    = input.parse
  def weight(s: String): Int = map(s).fold(_ + _.sumMap(weight))
  val siblings               = map.values
    .flatMap: (_, sibs) =>
      sibs.fproduct(sibs - _)
    .toMap
  map.findMap:
    case (self, (_, children)) =>
      for
        sibs        <- siblings.get(self)
        sibWeights   = sibs.map(weight)
        childWeights = children.map(weight)
        if childWeights.size == 1 && sibWeights.size == 1 && !sibWeights(weight(self))
      yield sibWeights.head - childWeights.head * children.size
end part2

extension (self: String)
  def parse: Map[String, (Int, Set[String])] =
    self.linesv.collectToMap:
      case s"$s (${I(i)})"       => s -> (i, Set.empty)
      case s"$s (${I(i)}) -> $d" => s -> (i, d.words.toSet)
