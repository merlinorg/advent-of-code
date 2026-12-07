package org.merlin.aoc
package year2026.day07mp

import lib.mp.*
import lib.{*, given}
import Location.*

import optimus.algebra.*
import optimus.optimization.*
import optimus.optimization.model.*

@main def part1(): Unit =
  println(part1(sample))
  println(part1(actual))

@main def part2(): Unit =
  println(part2(actual))

val sample: String = load("sample.txt")
val actual: String = load("actual.txt")

def part1(input: String): Vec2 =
  input.parse.location("SHOVEL")

def part2(input: String): Vec2 =
  input.parse.location("X")

extension (self: Vector[(String, Location)])
  def location(s: String): Vec2 =
    (self.mpSolve(s, _.x), self.mpSolve(s, _.y)).map1(_.toInt)

  private def mpSolve(s: String, f: Vec2 => Double): Long =
    solveUsingModel():
      val vars = self.toSet
        .flatMap:
          case (a, Absolute(_))    => Set(a)
          case (a, Relative(_, b)) => Set(a, b)
          case (a, Between(b, c))  => Set(a, b, c)
        .mapToC(MPFloatVar(-1.0e9, 1.0e9))

      minimize(vars(s))
        .subjectTo:
          self.map:
            case (a, Absolute(v))    => vars(a)     := Const(f(v))
            case (a, Relative(v, b)) => vars(a)     := vars(b) + f(v)
            case (a, Between(b, c))  => vars(a) * 2 := vars(b) + vars(c)
  end mpSolve
end extension

extension (self: String)
  def parse: Vector[(String, Location)] = self.linesv.collect:
    case s"${a} is at ${Vec2(v)}"         => a -> Absolute(v)
    case s"${a} is ${Vec2(v)} from ${b}"  => a -> Relative(v, b)
    case s"${a} is between ${b} and ${c}" => a -> Between(b, c)

enum Location:
  case Absolute(loc: Vec2)
  case Relative(delta: Vec2, from: String)
  case Between(a: String, b: String)
