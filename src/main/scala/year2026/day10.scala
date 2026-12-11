package org.merlin.aoc
package year2026.day10

import lib.{*, given}
import lib.queue.*

@main def part1(): Unit =
  println(part1(sample))
  println(part1(actual))

@main def part2(): Unit =
  println(part2(sample))
  println(part2(actual))

val sample: String = load("sample.txt")
val actual: String = load("actual.txt")

def part1(input: String): Long =
  input.linesv.chunks.productMap: grid =>
    val shelterDistance = grid.shelterDistances
    grid.gridIndices('@').sumMap(shelterDistance).toLong
end part1

def part2(input: String): Long =
  input.linesv.chunks.productMap: grid =>
    val shelterDistance              = grid.shelterDistances
    given Priority[(Set[Vec2], Int)] = Priority.least(_.maxMap(shelterDistance) + _, _._1)
    PriorityQueue.search((grid.gridIndices('@'), 0)): (robots, steps) =>
      Either.when(robots.sumMap(shelterDistance) == 0)(steps.toLong):
        CardinalDirections.map: dir =>
          (robots.move(dir, grid), steps + 1)
end part2

extension (self: Vector[String])
  def shelterDistances: Map[Vec2, Int] =
    self
      .gridIndices('S')
      .foldLeft(Map.empty[Vec2, Int]): (acc, loc) =>
        acc ++ floodfillDist(loc, loc => CardinalDirections.map(_ + loc).filterNot(self.is(_, '#')))

extension (self: Set[Vec2])
  def move(dir: Vec2, grid: Vector[String]): Set[Vec2] =
    self.map: robot =>
      if grid.is(robot + dir, '#') then robot else robot + dir
