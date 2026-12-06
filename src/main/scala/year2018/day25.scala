package org.merlin.aoc
package year2018.day25

import lib.{*, given}
import lib.map.*

@main def part1(): Unit =
  println(part1(sample))
  println(part1(actual))

val sample: String = load("sample.txt")
val actual: String = load("actual.txt")

def part1(input: String): Int =
  val points = input.parse

  val graph = points.allPairs
    .filter: (v1, v2) =>
      (v1 |-| v2) <= 3
    .foldLeft(points.mapToC(Set.empty[Vec4])):
      case (map, (v1, v2)) => map.union(v1, v2).union(v2, v1)

  Iterator
    .unfold(graph.keySet): points =>
      points.iterator
        .nextOption()
        .map: v =>
          val constellation = floodfill(v, graph)
          (constellation, points -- constellation)
    .size
end part1

type Vec4 = Vector[Int]

extension (self: String)
  def parse: Vector[Vec4] =
    self.linesv.map(_.integers)
end extension

extension (self: Vec4)
  def |-|(v: Vec4) =
    self.zip(v).sumMap((x, y) => (x - y).abs)
