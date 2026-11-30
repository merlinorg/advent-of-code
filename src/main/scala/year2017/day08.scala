package org.merlin.aoc
package year2017.day08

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
  input.parse
    .foldLeft(Map.empty[String, Int]):
      case (map, (v, op, amt, q, cond, value)) =>
        val result = map.getOrElse(v, 0) + amt * (if op == "dec" then -1 else 1)
        val update = eval(map.getOrElse(q, 0), cond, value)
        if update then map + (v -> result) else map
    .values
    .max
end part1

def part2(input: String): Long =
  input.parse
    .foldLeft((Map.empty[String, Int], 0)):
      case ((map, max), (v, op, amt, q, cond, value)) =>
        val result = map.getOrElse(v, 0) + amt * (if op == "dec" then -1 else 1)
        val update = eval(map.getOrElse(q, 0), cond, value)
        if update then (map + (v -> result), result max max) else (map, max)
    ._2
end part2

def eval(a: Int, op: String, b: Int): Boolean = op match
  case "==" => a == b
  case "!=" => a != b
  case ">=" => a >= b
  case ">"  => a > b
  case "<=" => a <= b
  case "<"  => a < b

extension (self: String)
  def parse: Vector[(String, String, Int, String, String, Int)] =
    self.linesv.collect:
      case s"$v $op ${I(amt)} if $q $cond ${I(value)}" =>
        (v, op, amt, q, cond, value)
