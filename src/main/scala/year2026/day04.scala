package org.merlin.aoc
package year2026.day04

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
  input.linesv.sumMap(instructions)

def part2(input: String): Long =
  instructions(input.filter(_ != '\n'))

def instructions(code: String): Int =
  (1 to code.length).findFirst: len =>
    (0 until len).forall: i =>
      val chars = (i until code.length by len).map(code).toSet
      chars.size == 1 || chars.size == 2 && chars('?')
