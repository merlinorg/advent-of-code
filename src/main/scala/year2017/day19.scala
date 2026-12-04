package org.merlin.aoc
package year2017.day19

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
  input.linesv.packerator.last()._3

def part2(input: String): Long =
  input.linesv.packerator.size - 1

extension (grid: Vector[String])
  def packerator: Iterator[(Vec2, Vec2, String)] =
    Iterator
      .iterate((grid.gridIndex('|'), South, "")): (loc, dir, acc) =>
        grid(loc) match
          case '+' if grid.get(loc + dir).forall(_ == ' ') =>
            val dir2 = Vector(dir.cw, dir.ccw).findFirst(dir => grid.get(loc + dir).exists(_ != ' '))
            (loc + dir2, dir2, acc)
          case '|' | '-' | '+'                             =>
            (loc + dir, dir, acc)
          case c                                           =>
            (loc + dir, dir, acc + c)
      .takeTo: (loc, _, _) =>
        grid.get(loc).forall(_ == ' ')
end extension
