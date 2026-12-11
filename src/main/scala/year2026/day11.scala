package org.merlin.aoc
package year2026.day11

import lib.{*, given}
import Op.*
import lib.interval.*

@main def part1(): Unit =
  println(part1(sample))
  println(part1(actual))

@main def part2(): Unit =
  println(part2(sample))
  println(part2(actual))

val sample: String = load("sample.txt")
val actual: String = load("actual.txt")

def part1(input: String): Long =
  input.parse.foldLeft(2026L):
    case (acc, Add(a, cond)) if cond.forall(_.accept(acc)) => acc + a
    case (acc, Sub(a, cond)) if cond.forall(_.accept(acc)) => a - acc
    case (acc, _)                                          => acc
end part1

def part2(input: String): Long =
  val intervals = input.parse.foldRight(List((2026L, 2026L))): (op, intervals) =>
    val inputs = intervals.flatMap: (min, max) =>
      val interval0            = op.cond.map:
        case Cond(true, b)  => (min.max(b), max)
        case Cond(false, b) => (min, max.min(b))
      val (priorMin, priorMax) = op match
        case Add(a, _) => (min - a, max - a)
        case Sub(a, _) => (a - max, a - min)
      val interval1            = op.cond match
        case Some(Cond(true, b))  => (priorMin, priorMax.min(b - 1L))
        case Some(Cond(false, b)) => (priorMin.max(b + 1L), priorMax)
        case None                 => (priorMin, priorMax)
      (interval0 ?: List(interval1)).filter(_.range >= 1)

    inputs.sorted.foldLeft(List.empty[Interval]):
      case ((headMin, headMax) :: tail, (min, max)) if headMax >= min - 1 =>
        (headMin, headMax.max(max)) :: tail
      case (list, interval)                                               =>
        interval :: list

  intervals.sumMap(_.range)
end part2

extension (self: String)
  def parse: Vector[Op] =
    self.linesv.collect:
      case s"acc = acc + ${L(a)}"                        => Add(a, None)
      case s"acc = acc + ${L(a)} if acc ${C(c)} ${L(b)}" => Add(a, Some(Cond(c == '<', b)))
      case s"acc = ${L(a)} - acc"                        => Sub(a, None)
      case s"acc = ${L(a)} - acc if acc ${C(c)} ${L(b)}" => Sub(a, Some(Cond(c == '<', b)))

enum Op:
  def cond: Option[Cond]
  case Add(a: Long, cond: Option[Cond])
  case Sub(a: Long, cond: Option[Cond])

case class Cond(lt: Boolean, b: Long):
  def accept(acc: Long): Boolean = if lt then acc < b else acc > b
