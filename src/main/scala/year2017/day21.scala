package org.merlin.aoc
package year2017.day21

import lib.{*, given}

@main def part1(): Unit =
  println(part1(sample))
  println(part1(actual))

@main def part2(): Unit =
  println(part2(sample))
  println(part2(actual))

val sample: String = load("sample.txt")
val actual: String = load("actual.txt")

val start = Vector(".#.", "..#", "###")

def part1(input: String): Long =
  input.parse
    .picturator(start)
    .nth(if input.length < 256 then 2 else 5)
    .countC('#')

def part2(input: String): Long =
  input.parse
    .picturator(start)
    .nth(if input.length < 256 then 2 else 18)
    .countC('#')

type Rules = Map[Vector[String], Vector[String]]

extension (self: Rules)
  def picturator(init: Vector[String]): Iterator[Vector[String]] =
    Iterator.iterate(init): picture =>
      val size = picture.width
      val div  = if size % 2 == 0 then 2 else 3
      (0 until size by div).toVector.flatMap: y =>
        val row = picture.slice(y, y + div)
        (0 until size by div)
          .map: x =>
            self(row.map(_.slice(x, x + div)))
          .foldLeft(Vector.empty[String]): (acc, box) =>
            if acc.isEmpty then box
            else acc.zip(box).map(_.fold(_ + _))
end extension

extension (self: String)
  def parse: Rules =
    self.linesv
      .collect:
        case s"$a => $b" =>
          a.split('/').toVector -> b.split('/').toVector
      .flatMap: (from, to) =>
        Vector(from, from.flipX).flatMap(f => Iterator.iterate(f)(_.cw).take(4)).strengthR(to)
      .toMap
