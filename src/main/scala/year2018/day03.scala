package org.merlin.aoc
package year2018.day03

import lib.{*, given}
import lib.map.*

@main def part1(): Unit =
  println(part1(sample))
  println(part1(actual))

@main def part2(): Unit =
  println(part2(sample))
  println(part2(actual))

val sample: String = load("sample.txt")
val actual: String = load("actual.txt")

def part1(input: String): Long =
  input.parse.paint.values.count(_.size > 1)
end part1

def part2(input: String): Long =
  val map      = input.parse.paint
  val allIds   = map.values.flatten.toSet
  val multiIds = map.values.filter(_.size > 1).flatten.toSet
  (allIds -- multiIds).head
end part2

type Claim = (id: Long, l: Int, t: Int, w: Int, h: Int)

extension (self: String)
  def parse: Vector[Claim] =
    self.linesv.collect:
      case s"#${L(id)} @ ${I(x)},${I(y)}: ${I(w)}x${I(h)}" => (id, x, y, w, h)

extension (self: Vector[Claim])
  def paint: Map[(Int, Int), Set[Long]] =
    self.foldLeft(Map.empty[(Int, Int), Set[Long]]): (map, claim) =>
      map.unionAll(claim.paint)

extension (self: Claim)
  def paint: Map[(Int, Int), Long] =
    val coords = for
      x <- self.l until self.l + self.w
      y <- self.t until self.t + self.h
    yield x -> y
    coords.mapToC(self.id)
