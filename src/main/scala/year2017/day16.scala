package org.merlin.aoc
package year2017.day16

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

def part1(input: String): String =
  input.parse.dance(input.start)

def part2(input: String): String =
  val steps = input.parse
  Iterator
    .iterate((input.start, 0, Map.empty[String, Int])): (s, index, seen) =>
      (steps.dance(s), index + 1, seen + (s -> index))
    .findMap: (state, index, seen) =>
      Option.when(seen.contains(state)):
        val remaining = (1_000_000_000 - seen(state)) % (index - seen(state))
        Iterator.iterate(state)(steps.dance).nth(remaining)

extension (self: Vector[Op])
  def dance(s: String): String =
    self.foldLeft(s):
      case (s, Spn(i))    =>
        s.takeRight(i) ++ s.dropRight(i)
      case (s, Exg(a, b)) =>
        s.updated(a, s(b)).updated(b, s(a))
      case (s, Prt(a, b)) =>
        val x = s.indexOf(a)
        val y = s.indexOf(b)
        s.updated(x, s(y)).updated(y, s(x))
end extension

extension (self: String)
  def start: String     =
    ('a' to (if self.length < 50 then 'e' else 'p')).mkString
  def parse: Vector[Op] =
    self.commaSeparated.collect:
      case s"s${I(i)}"         => Spn(i)
      case s"x${I(a)}/${I(b)}" => Exg(a, b)
      case s"p${C(a)}/${C(b)}" => Prt(a, b)

enum Op:
  case Spn(i: Int)
  case Exg(a: Int, b: Int)
  case Prt(a: Char, b: Char)
