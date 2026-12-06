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

def part2Alt(input: String): Long =
  instructions(input.filter(_ != '\n'))

def instructions(code: String): Int =
  (1 to code.length).first: len =>
    (0 until len).forall: i =>
      ((i until code.length by len).map(code).toSet - '?').size <= 1

def instructionsAlt(code: String): Int =
  (1 until code.length).first(i =>
    code.grouped(i).toVector.map(_.padTo(i, '?')).transpose.map(_.toSet - '?').forall(_.size <= 1)
  )
