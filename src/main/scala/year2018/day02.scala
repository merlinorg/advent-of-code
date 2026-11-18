package org.merlin.aoc
package year2018.day02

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
  val counts = input.linesv.map: line =>
    line.toVector.toBag.values.toSet
  counts.count(_(2)) * counts.count(_(3))

def part2(input: String): String =
  input.linesv
    .flatMap: line =>
      line.indices.map: index =>
        line.updated(index, ' ')
    .scanLeft("" -> Set.empty[String]):
      case ((str, seen), next) =>
        (next, seen + str)
    .findMap: (str, seen) =>
      Option.when(seen(str))(str.filterNot(_ == ' '))
