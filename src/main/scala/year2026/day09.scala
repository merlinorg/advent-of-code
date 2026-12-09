package org.merlin.aoc
package year2026.day09

import lib.{*, given}

@main def part1(): Unit =
  println(part1(sample))
  println(part1(actual))

val sample: String = load("sample.txt")
val actual: String = load("actual.txt")

def part1(input: String): Long =
  val grid = Iterator
    .iterate(input.linesv): grid =>
      grid.gridMap: (c, loc) =>
        if c != '.' then c
        else
          grid
            .connections(loc, _ => false)
            .fold('.'): foo =>
              Traces.findMap: (c, dirs) =>
                Option.when(dirs.forall(dir => foo.contains(loc + dir)))(c)
    .steadyState()
  grid.gridIterator.sumMap: (loc, char) =>
    Costs.getOrElse(char, 0).toLong * (1 + loc.y + 1000 * loc.x)
end part1

@main def part2(): Unit =
  println(part2(sample))
  println(part2(actual))

def part2(input: String): Long =
  val grid = Iterator
    .iterate(input.linesv): grid =>
      val regions = grid.gridIterator.foldLeft(Vector.empty[Set[Vec2]]):
        case (regions, (loc, char)) =>
          if regions.exists(_(loc)) || char == '.' || char == '#' then regions
          else
            def neighbours(loc: Vec2): Set[Vec2] =
              Traces(grid(loc)).map(loc + _).filter(grid.get(_).exists(Traces.contains))
            regions :+ floodfill(loc, neighbours)
      println(s"Dots: ${grid.countC('.')}")
      println(s"Regions: ${regions.size}")

      grid.gridMap: (c, loc) =>
        def formsALoop(blank: Vec2): Boolean =
          grid
            .incomingNeighbours(loc)
            .exists: a =>
              grid
                .incomingNeighbours(blank)
                .exists: b =>
                  regions.exists(r => r(a) && r(b))

        if c != '.' then c
        else
          grid
            .connections(loc, formsALoop)
            .fold('.'): foo =>
              Traces.findMap: (c, dirs) =>
                Option.when(dirs.forall(dir => foo.contains(loc + dir)))(c)
    .steadyState()
  println(grid.mkString("\n"))
  grid.gridIterator.sumMap: (loc, char) =>
    Costs.getOrElse(char, 0).toLong * (1 + loc.y + 1000 * loc.x)
end part2

extension (self: Vector[String])
  def connections(loc: Vec2, forbidden: Vec2 => Boolean): Option[Vector[Vec2]] =
    val blanks    = loc.neighbours.filter: n =>
      self.is(n, '.') && !forbidden(n)
    val mandatory = incomingNeighbours(loc)
    val foo       = if mandatory.size == 2 then mandatory else mandatory ++ blanks
    Option.when(foo.size == 2)(foo)
  end connections

  def incomingNeighbours(loc: Vec2): Vector[Vec2] =
    loc.neighbours.filter: n =>
      self
        .get(n)
        .exists: char =>
          Traces
            .getOrElse(char, Set.empty)
            .exists: dir =>
              n + dir == loc
end extension

extension (self: String)
  def parse: Vector[Vector[Int]] =
    self.linesv.map: lne =>
      lne.integers

val Traces = Map(
  '|' -> Set(North, South),
  '-' -> Set(West, East),
  'F' -> Set(South, East),
  'J' -> Set(West, North),
  '7' -> Set(West, South),
  'L' -> Set(North, East),
)

val Costs = Map(
  '|' -> 2,
  '-' -> 3,
  'F' -> 5,
  '7' -> 7,
  'L' -> 11,
  'J' -> 13,
)
