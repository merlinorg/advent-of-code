package org.merlin.aoc
package year2026.day10

import lib.{*, given}
import lib.queue.*
import scala.collection.mutable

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
    grid
      .gridIndices('@')
      .sumMap: robot =>
        shortestPath(
          robot,
          grid.is(_, 'S'),
          _.neighbours.filterNot(grid.is(_, '#')),
        ).get.size.toLong - 1
end part1

def part2(input: String): Long =
  input.linesv.chunks.productMap: grid =>
    val dist = Iterator
      .iterate((grid.gridIndices('S'), 0, Map.empty[Vec2, Int])): (locs, steps, dist) =>
        (
          locs.cross(CardinalDirections).map(_ + _).filterNot(grid.is(_, '#')).toSet -- dist.keys,
          steps + 1,
          dist ++ locs.mapToC(steps),
        )
      .findMap: (locs, _, dists) =>
        Option.when(locs.isEmpty)(dists)

    given Priority[(Long, Set[Vec2])] = Priority.least: (steps, robots) =>
      steps + robots.maxMap(dist)

    // TODO: priority queue A*
    val robots = grid.gridIndices('@')
    val best   = mutable.Map(robots -> 0L)
    PriorityQueue.unfold((0L, robots)): (steps, robots) =>
      Either.when(robots.forall(grid.is(_, 'S')))(steps):
        for
          dir <- CardinalDirections
          next = robots.map: robot =>
                   if grid.is(robot + dir, '#') then robot else robot + dir
          if best.get(next).forall(_ > steps + 1)
        yield
          best.update(next, steps + 1)
          (steps + 1, next)
end part2
