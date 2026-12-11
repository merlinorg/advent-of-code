package org.merlin.aoc
package year2025
package day05

import lib.impl.StringOps.*
import lib.impl.TupleOps.*
import lib.impl.VectorOps.*
import lib.interval.*
import lib.io.{*, given}

@main def part1(): Unit =
  println(part1(sample))
  println(part1(actual))

@main def part2(): Unit =
  println(part2(sample))
  println(part2(actual))

val sample: String = load("sample.txt")
val actual: String = load("actual.txt")

def part1(input: String): Long =
  val (fresh, ingredients) = input.parse
  ingredients.count(fresh.contains)

def part2(input: String): Long =
  input.parse._1.size

extension (self: String)
  def parse: (Diet, Vector[Long]) = self.linesv.bichunk.bimap(
    _.flatMap(Interval.unapply).toDiet,
    _.map(_.toLong),
  )
