package org.merlin.aoc
package year2026.day03

import lib.{*, given}

@main def part1(): Unit =
  println(part1(sample1))
  println(part1(actual))

@main def part2(): Unit =
  println(part2(sample2))
  println(part2(actual))

val sample1: String = load("sample1.txt")
val sample2: String = load("sample2.txt")
val actual: String  = load("actual.txt")

def part1(input: String): Long =
  val grid    = input.linesv
  val (w, h)  = grid.dimensions
  val squares = for
    x <- 0 until (w - 1)
    y <- 0 until (h - 1)
    s <- 1 until ((w - x) min (h - y))
    if grid.is((x, y), '#') &&
      grid.is((x + s, y), '#') &&
      grid.is((x + s, y + s), '#') &&
      grid.is((x, y + s), '#')
  yield (x, y, s)
  squares.size
end part1

def part2(input: String): Long =
  val grid    = input.linesv
  val (w, h)  = grid.dimensions
  val squares = for
    x <- 0 until (w - 1)
    y <- 0 until (h - 1)
    s <- 1 until ((w - x) min (h - y))
    r <- 0 until s
    if grid.is((x + r, y), '#') &&
      grid.is((x + s, y + r), '#') &&
      grid.is((x + s - r, y + s), '#') &&
      grid.is((x, y + s - r), '#')
  yield (x, y, s, r)
  squares.size
end part2
