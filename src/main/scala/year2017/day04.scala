package org.merlin.aoc
package year2017.day04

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
  input.linesv.count: line =>
    val words = line.words
    words.distinct.size == words.size
end part1

def part2(input: String): Long =
  input.linesv.count: line =>
    val words = line.words.map(_.sorted)
    words.distinct.size == words.size
end part2
