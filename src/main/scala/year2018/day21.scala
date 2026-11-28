package org.merlin.aoc
package year2018.day21

import lib.{*, given}
import year2018.day16.Op
import year2018.day19.parse

@main def part1(): Unit =
  println(part1(actual))

@main def part2(): Unit =
  println(part2(actual))

val actual: String = load("actual.txt")

def part1(input: String): Long =
  val (pc, statements) = input.parse
  (0 to 16777215)
    .foldLeft(0 -> Long.MaxValue):
      case ((rm, min), r0) =>
        instructions(r0, min) match
          case Some(min) => r0 -> min
          case None      => rm -> min
    ._1
end part1

def solve(r0: Int, pc: Int, statements: Vector[(Op, Int, Int, Int)]): Long =
  Iterator
    .iterate((Vector(r0, 0, 0, 0, 0, 0), 0)): (registers, count) =>
      val (op, a, b, c) = statements(registers(pc))
      (op.apply(a, b, c)(registers).updatedWith(pc)(_ + 1), count + 1)
    .findMap: (registers, count) =>
      Option.when(registers(pc) >= statements.size):
        count
end solve

// embarrassing, but thought is hard
def part2(input: String): Long =
  import scala.collection.parallel.CollectionConverters.*
  (0 to 16777215).par
    .flatMap: r0 =>
      instructions(r0, Long.MaxValue).strengthL(r0)
    .maxBy(_._2)
    ._1
end part2

// approximately
def instructions(r0: Int, min: Long): Option[Long] =
  val seen   = scala.collection.mutable.Set.empty[(Int, Int, Int, Int, Int)]
  var result = Option.empty[Long]
  var n      = 0L

  var R0 = r0
  var R1 = 0
  var R2 = 0
  var R3 = 0
  var R4 = 0

//  0 seti 123 0 4
//  1 bani 4 456 4
//  2 eqri 4 72 4
//  3 addr 4 5 5
//  4 seti 0 0 5
//  5 seti 0 3 4
//  6 bori 4 65536 1
  R1 = 65536
//  7 seti 2024736 3 4
  R4 = 2024736
  var done    = false
  var success = false
  n += 7
  while !done do
    if !seen.add((R0, R1, R2, R3, R4)) || n > min then done = true
    end if
//  8 bani 1 255 2
//  9 addr 4 2 4
// 10 bani 4 16777215 4
// 11 muli 4 65899 4
// 12 bani 4 16777215 4
    R4 = (((R4 + (R1 & 255)) & 16777215) * 65899) & 16777215
// 13 gtir 256 1 2
    n += 8
// 14 addr 2 5 5
// 15 addi 5 1 5
// 16 seti 27 7 5
    if R1 < 256 then
// 28 eqrr 4 0 2
// 29 addr 2 5 5
      if R4 == R0 then
        n += 2
        done = true
        success = true
        result = Some(n)
      else
// 30 seti 5 6 5
//  6 bori 4 65536 1
        R1 = R4 | 65536
//  7 seti 2024736 3 4
        R4 = 2024736
        n += 6
      end if
    else
      R1 = R1 / 256
      n += 7 + R1 * 7
// 17 seti 0 1 2
// 18 addi 2 1 3
// 19 muli 3 256 3
// 20 gtrr 3 1 3
// 21 addr 3 5 5
// 22 addi 5 1 5
// 24 addi 2 1 2
// 25 seti 17 0 5
// 23 seti 25 2 5
// 26 setr 2 3 1
// 27 seti 7 9 5
    end if
  end while
  result
end instructions
