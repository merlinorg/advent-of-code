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
  val p = input.parse
  p.keys
    .findFirst: s =>
      !p.values.exists(v => v._2(s))
end part1

def part2(input: String): Long =
  val p                      = input.parse
  def weight(s: String): Int =
    val (w, set) = p(s)
    w + set.sumMap(weight)
  val siblings               = p.values
    .flatMap: (_, set) =>
      set.fproduct(set - _)
    .toMap
  p.findMap:
    case (s, (w, childs)) =>
      siblings
        .get(s)
        .flatMap: sibs =>
          val sibWeights   = sibs.map(weight)
          val childWeights = childs.map(weight)
          Option.when(childWeights.size == 1 && sibWeights.size == 1 && !sibWeights(w)):
            sibWeights.head - childWeights.head * childs.size
end part2

extension (self: String)
  def parse: Map[String, (Int, Set[String])] =
    self.linesv.collectToMap:
      case s"$s (${I(i)})"       => s -> (i, Set.empty)
      case s"$s (${I(i)}) -> $d" => s -> (i, d.words.toSet)
