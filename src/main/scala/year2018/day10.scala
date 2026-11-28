package org.merlin.aoc
package year2018.day10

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
  input.parse.pointerator
    .findMap: points =>
      val positions = points.map(_._1)
      Option.when(positions.toSet.complete):
        positions.toGrid.mkString("\n")
end part1

def part2(input: String): Long =
  input.parse.pointerator
    .countUntil: points =>
      points.map(_._1).toSet.complete
end part2

extension (self: String)
  def parse: Vector[(Vec2, Vec2)] =
    self.linesv.collect:
      case s"position=<${I(x)},${I(y)}> velocity=<${I(dx)},${I(dy)}>" => (x -> y, dx -> dy)

extension (self: Vector[(Vec2, Vec2)])
  def pointerator: Iterator[Vector[(Vec2, Vec2)]] =
    Iterator.iterate(self): points =>
      points.map: (pos, vel) =>
        (pos + vel, vel)

extension (self: Set[Vec2])
  def complete: Boolean =
    self.exists: point =>
      (point until (point.x, point.y + 7)).forall(self)
