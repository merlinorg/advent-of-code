package org.merlin.aoc
package year2026.day09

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
  Iterator
    .iterate(input.linesv): grid =>
      grid.gridMap: (c, loc) =>
        if c == '.' then grid.deduceCharacter(loc, _ => false) else c
    .resultMap: grid =>
      grid.totalCost
end part1

def part2(input: String): Long =
  Iterator
    .iterate(input.linesv): grid =>
      val regions = grid.disjointRegions
      println(s"Dots: ${grid.countC('.')}")
      println(s"Regions: ${regions.size}")
      grid.gridMap: (c, loc) =>
        def formsALoop(blank: Vec2): Boolean = // format: off
          grid.existingConnections(loc).exists: a =>
            grid.existingConnections(blank).exists: b =>
              regions.exists(r => r(a) && r(b)) // format: on
        if c == '.' then grid.deduceCharacter(loc, formsALoop) else c
    .resultMap: grid =>
      grid.totalCost
end part2

extension (self: Vector[String])
  def deduceCharacter(loc: Vec2, forbidden: Vec2 => Boolean): Char =
    deduceConnection(loc, forbidden).fold('.'): neighbours =>
      TraceChar(neighbours.map(_ - loc).toSet)

  private def deduceConnection(loc: Vec2, forbidden: Vec2 => Boolean): Option[Vector[Vec2]] =
    val blanks      = loc.neighbours.filter(self.is(_, '.')).filterNot(forbidden)
    val connections = existingConnections(loc)
    Option(if connections.size == 2 then connections else connections ++ blanks).filter(_.size == 2)
  end deduceConnection

  def existingConnections(loc: Vec2): Vector[Vec2] =
    loc.neighbours.filter: n =>
      self.is(n, Traces.get(_).fold(false)(_.to.exists(n + _ == loc)))

  def disjointRegions: Vector[Set[Vec2]] =
    self.gridIterator.foldLeft(Vector.empty[Set[Vec2]]):
      case (regions, (loc, char)) =>
        if regions.exists(_(loc)) || char == '.' || char == '#' then regions
        else regions :+ floodfill(loc, self.existingConnections)

  def totalCost: Long =
    self.gridIterator.sumMap: (loc, char) =>
      Traces.get(char).fold(0L)(_.cost * (1 + loc.y + 1000 * loc.x))
end extension

extension (self: String)
  def parse: Vector[Vector[Int]] =
    self.linesv.map: lne =>
      lne.integers

val Traces: Map[Char, (cost: Long, to: Set[Vec2])] = Map(
  '|' -> (2L  -> Set(North, South)),
  '-' -> (3L  -> Set(West, East)),
  'F' -> (5L  -> Set(South, East)),
  '7' -> (7L  -> Set(West, South)),
  'L' -> (11L -> Set(North, East)),
  'J' -> (13L -> Set(West, North)),
)

val TraceChar = Traces.map((k, v) => v.to -> k)
