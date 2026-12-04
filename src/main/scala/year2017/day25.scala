package org.merlin.aoc
package year2017.day25

import lib.{*, given}

@main def part1(): Unit =
  println(part1(sample))
  println(part1(actual))

val sample: String = load("sample.txt")
val actual: String = load("actual.txt")

def part1(input: String): Long =
  val (start, steps, rules) = input.parse
  Iterator
    .iterate((start, 0, Map.empty[Int, Int])): (state, pos, tape) =>
      val (dst, move, write) = rules(state, tape.getOrElse(pos, 0))
      (dst, pos + move, tape.updated(pos, write))
    .nthMap(steps): (_, _, tape) =>
      tape.values.countA(1)

extension (self: String)
  def parse: (Char, Int, Map[(Char, Int), (Char, Int, Int)]) =
    val chunks = self.linesv.chunks
    val start  = chunks(0)(0).state
    val steps  = chunks(0)(1).integers.head
    val rules  = chunks.tail.flatMap: chunk =>
      val src = chunk(0).state
      chunk.tail
        .grouped(4)
        .map: sub =>
          val value = sub(0).integers.head
          val write = sub(1).integers.head
          val move  = if sub(2).contains("right") then 1 else -1
          val dst   = sub(3).state
          (src, value) -> (dst, move, write)
    (start, steps, rules.toMap)
  end parse

  def state: Char =
    "(?<=state )(.)".r.findFirstIn(self).get.head
end extension
