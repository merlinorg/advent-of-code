package org.merlin.aoc
package year2018.day11

import lib.{*, given}
import lib.memo.*

@main def part1(): Unit =
  println(part1(sample))
  println(part1(actual))

@main def part2(): Unit =
  println(part2(sample))
  println(part2(actual))

val sample: String = load("sample.txt")
val actual: String = load("actual.txt")

def part1(input: String): String =
  val serial                   = input.toInt

  def power(p: Vec2): Int      =
    val value = ((p.x + 10L) * p.y + serial) * (p.x + 10)
    ((value / 100) % 10 - 5).toInt

  def totalPower(p: Vec2): Int =
    val powers = for
      dx <- 0 to 2
      dy <- 0 to 2
    yield power(p + (dx -> dy))
    powers.sum

  val best = for
    x <- (1 to 298).iterator
    y <- (1 to 298).iterator
  yield (totalPower(x -> y), x, y)

  best.maxBy(_.head).tail.toList.mkString(",")
end part1

def part2(input: String): String =
  val serial              = input.toInt

  def power(p: Vec2): Int =
    val value = ((p.x + 10L) * p.y + serial) * (p.x + 10)
    ((value / 100) % 10 - 5).toInt

  val summedPower = Memoize[(Int, Int), Int]:
    case ((x, y), _) if x == 0 || y == 0 => 0
    case ((x, y), loop) if x > y         =>
      loop((x - 1, y)) + (1 to y).sumMap(power(x, _))
    case ((x, y), loop)                  =>
      loop((x, y - 1)) + (1 to x).sumMap(power(_, y))

  def totalPower(x: Int, y: Int, s: Int): Int =
    summedPower((x + s - 1, y + s - 1)) + summedPower((x - 1, y - 1)) -
      summedPower((x - 1, y + s - 1)) - summedPower((x + s - 1, y - 1))

  val best = for
    s <- (3 to 300).iterator
    x <- (1 to (301 - s)).iterator
    y <- (1 to (301 - s)).iterator
  yield (totalPower(x, y, s), x, y, s)

  best.maxBy(_.head).tail.toList.mkString(",")
end part2
