package org.merlin.aoc
package year2026.day05

import lib.{*, given}
import Op.*

@main def part1(): Unit =
  println(part1(sample))
  println(part1(actual))

@main def part2(): Unit =
  println(part2(sample))
  println(part2(actual))

val sample: String = load("sample.txt")
val actual: String = load("actual.txt")

def part1(input: String): Long =
  val buttons = input.parse
  Iterator
    .iterate(Set(0L)): values =>
      values.flatMap(x => buttons.map(_.apply(x)))
    .nthMap(3)(_.sum)

def part2(input: String): Long =
  val buttons = input.parse
  floodfill(0L, sum => buttons.map(_.apply(sum)).filter(_ < 10000)).sum

def part2Alt(input: String): Long =
  val buttons = input.parse
  Iterator
    .iterate(Set(0L)): values =>
      values ++ values.flatMap(x => buttons.map(_.apply(x))).filter(_ < 10000)
    .findPair: (s0, s1) =>
      Option.when(s0.size == s1.size)(s0.sum)

enum Op:
  case Dig(a: Int)
  case Mul(a: Int)
  case Div(a: Int)
  case Sed(a: Int, b: Int)
  case Oct
  case Bsp

extension (self: Op)
  def apply(x: Long): Long = self match
    case Dig(i)    => x * 10 + i
    case Mul(i)    => x * i
    case Div(i)    => x / i
    case Sed(a, b) => x.toString.replace(s"$a", s"$b").toLong
    case Oct       => x.toOctalString.toLong
    case Bsp       => x / 10

extension (self: String)
  def parse: Vector[Op] =
    self.spaceSeparated.collect:
      case s"[${I(a)}]"          => Dig(a)
      case s"[*${I(a)}]"         => Mul(a)
      case s"[/${I(a)}]"         => Div(a)
      case s"[${I(a)}->${I(b)}]" => Sed(a, b)
      case s"[oct]"              => Oct
      case s"[bksp]"             => Bsp
end extension
