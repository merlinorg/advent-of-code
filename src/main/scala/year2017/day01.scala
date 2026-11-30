package org.merlin.aoc
package year2017.day01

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
  (input :+ input.head).slidingPairs.filter(_ == _).sumMap(_._1.asDigit)

def part2(input: String): Long =
  input.zip(input.splitAt(input.size / 2).swap.toList.mkString).filter(_ == _).sumMap(_._1.asDigit)
