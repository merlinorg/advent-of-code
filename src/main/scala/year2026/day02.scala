package org.merlin.aoc
package year2026.day02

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

val rgb    = "roygbv"
val rgbRgb = rgb * 2

def part1(input: String): Long =
  input.foldLeft(0): (dist, c) =>
    dist + rgbRgb.indexOf(c, 1 + dist % rgb.length) - dist % rgb.length

def part2(input: String): Long =
  input.length * 6 - 5 + rgb.tail.takeWhile(!input.contains(_)).size
  // (rgb.head +: rgb.tail.toVector.reverse)
  //   .foldLeft((input.toBag, 1)):
  //     case ((chars, dist), char) =>
  //       (chars - char, if chars.isEmpty then dist else dist - 1 + chars.getOrElse(char, 0) * rgb.length)
  //   ._2
