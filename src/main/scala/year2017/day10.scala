package org.merlin.aoc
package year2017.day10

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
  solve(input.integers).take(2).product
end part1

def part2(input: String): String =
  solve((input.toVector.map(_.toInt) ++ Vector(17, 31, 73, 47, 23)) * 64)
    .grouped(16)
    .map: v =>
      val s = v.foldLeft(0)(_ ^ _).toHexString
      if s.length == 1 then s"0$s" else s
    .mkString
end part2

def solve(lengths: Vector[Int]): Vector[Int] =
  val count = if lengths.size == 4 then 5 else 256
  lengths
    .foldLeft((0, 0, (0 until count).toVector)):
      case ((index, skip, vector), length) =>
        val wrap = length - (count - index)
        val next = if wrap > 0 then
          val part = (vector.takeRight(length - wrap) ++ vector.take(wrap)).reverse
          part.takeRight(wrap) ++ vector.slice(wrap, index) ++ part.take(length - wrap)
        else vector.take(index) ++ vector.slice(index, index + length).reverse ++ vector.takeRight(-wrap)
        ((index + length + skip) % count, skip + 1, next)
    ._3
end solve
