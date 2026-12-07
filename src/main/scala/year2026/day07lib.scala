package org.merlin.aoc
package year2026.day07lib

import lib.gauss.*
import lib.{*, given}

@main def part1(): Unit =
  println(part1(sample))
  println(part1(actual))

@main def part2(): Unit =
  println(part2(actual))

val sample: String = load("sample.txt")
val actual: String = load("actual.txt")

def part1(input: String): Vec2 =
  input.parse.location("SHOVEL")

def part2(input: String): Vec2 =
  input.parse.location("X")

extension (self: Vector[(Row, Vec2)])
  def location(s: String): Vec2 =
    (self.libSolve(s, _.x), self.libSolve(s, _.y)).map1(_.toInt)

  private def libSolve(s: String, f: Vec2 => Double): Double =
    solve(s, self.map((row, vec) => row -> f(vec))).get
end extension

extension (self: String)
  def parse: Vector[(Row, Vec2)] = self.linesv.collect:
    case s"${a} is at ${Vec2(v)}"         => Map(a -> 1.0)                       -> v
    case s"${a} is ${Vec2(v)} from ${b}"  => Map(a -> 1.0, b -> -1.0)            -> v
    case s"${a} is between ${b} and ${c}" => Map(a -> 2.0, b -> -1.0, c -> -1.0) -> Origin
