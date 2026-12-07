package org.merlin.aoc
package year2026.day07

import lib.{*, given}
import Location.*

@main def part1(): Unit =
  println(part1(sample))
  println(part1(actual))

@main def part2(): Unit =
  println(part2(actual))

val sample: String = load("sample.txt")
val actual: String = load("actual.txt")

def part1(input: String): Vec2 =
  input.parse.toMap.location("SHOVEL")

extension (self: Map[String, Location])
  def location(s: String): Vec2 =
    self(s) match
      case Absolute(v)    => v
      case Relative(v, a) => self.location(a) + v
      case Between(a, b)  => (self.location(a) + self.location(b)) / 2
end extension

def part2(input: String): Vec2 =
  input.parse.location("X")

extension (self: Vector[(String, Location)])
  def location(s: String): Vec2 =
    val equations = self.map:
      case (a, Absolute(v))    => Map(a -> 1.0, _X -> v.x.toDouble, _Y -> v.y.toDouble)
      case (a, Relative(v, b)) => Map(a -> 1.0, b -> -1.0, _X -> v.x.toDouble, _Y -> v.y.toDouble)
      case (a, Between(b, c))  => Map(a -> 2.0, b -> -1.0, c -> -1.0, _X -> 0.0, _Y -> 0.0)
    val matrix    = equations.foldLeft(Map.empty[String, Row])(_.add(_))
    if matrix(s).exists((a, b) => a != s && !a.startsWith("#") && b.abs > Epsilon) then throw Error("Unsolvable")
    (matrix(s)(_X), matrix(s)(_Y)).map1(_.toInt)
end extension

type Row    = Map[String, Double]
type Matrix = Map[String, Row]
val Epsilon  = 1.0e-10
val (_X, _Y) = ("#x", "#y")

extension (self: Matrix)
  def add(equation: Row): Matrix =
    val row = self.foldLeft(equation)(_.eliminate.tupled(_))
    row
      .find((variable, value) => !variable.startsWith("#") && value.abs >= Epsilon)
      .fold(self): (variable, value) =>
        val normalized = row.view.mapValues(_ / value).toMap
        self.view.mapValues(_.eliminate(variable, normalized)).toMap + (variable -> normalized)

extension (self: Row)
  def eliminate(variable: String, coefficients: Row): Row =
    val value = self.getOrElse(variable, 0.0)
    if value.abs < Epsilon then self
    else
      coefficients.foldLeft(self):
        case (equation, (a, v)) =>
          equation.updated(a, equation.getOrElse(a, 0.0) - value * v)

extension (self: String)
  def parse: Vector[(String, Location)] = self.linesv.collect:
    case s"${a} is at ${Vec2(v)}"         => a -> Absolute(v)
    case s"${a} is ${Vec2(v)} from ${b}"  => a -> Relative(v, b)
    case s"${a} is between ${b} and ${c}" => a -> Between(b, c)

enum Location:
  case Absolute(loc: Vec2)
  case Relative(delta: Vec2, from: String)
  case Between(a: String, b: String)
