package org.merlin.aoc
package year2018.day06

import lib.{*, given}

@main def part1(): Unit =
  println(part1(sample))
  println(part1(actual))

@main def part2(): Unit =
  println(part2(sample))
  println(part2(actual))

val sample: String = load("sample.txt")
val actual: String = load("actual.txt")

def part1(input: String): Long =
  val coords                 = input.parse
  val (x0, x1)               = coords.rangeMap(_.x)
  val (y0, y1)               = coords.rangeMap(_.y)
  val min                    = (x0 + y0 - y1, y0 + x0 - x1)
  val max                    = (x1 + y1 - y0, y1 + x1 - x0)
  def edgy(p: Vec2): Boolean = p.x == min.x || p.x == max.x || p.y == min.y || p.y == max.y

  coords.maxMap: p =>
    def closest(q: Vec2): Boolean = (p |-| q) < coords.view.filter(_ != p).minMap(_ |-| q)
    val area                      = floodfill(p, q => if edgy(q) then Vector.empty else q.neighbours.filter(closest))
    if area.exists(edgy) then 0 else area.size
end part1

def part2(input: String): Long =
  val coords                   = input.parse
  val (x0, x1)                 = coords.rangeMap(_.x)
  val (y0, y1)                 = coords.rangeMap(_.y)
  val limit                    = if coords.size == 6 then 32 else 10000
  def within(q: Vec2): Boolean = coords.sumMap(_ |-| q) < limit
  floodfill(((x0 + x1) / 2, (y0 + y1) / 2), _.neighbours.filter(within)).size

extension (self: String)
  def parse: Vector[Vec2] =
    self.linesv.flatMap(Vec2.unapply)
