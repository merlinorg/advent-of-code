package org.merlin.aoc
package year2017.day12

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
  floodfill(0, input.parse).size

def part2(input: String): Long =
  Iterator
    .iterate(input.parse): graph =>
      graph.removedAll:
        floodfill(graph.keys.head, graph)
    .countUntil: graph =>
      graph.isEmpty

extension (self: String)
  def parse: Map[Int, Set[Int]] =
    self.linesv
      .map: line =>
        line.integers.split1
      .mapToMap: (from, tos) =>
        from -> tos.toSet
