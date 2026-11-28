package org.merlin.aoc
package year2018.day18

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
  val result = Iterator
    .iterate(input.linesv)(_.step)
    .nth(10)
  result.countC('|') * result.countC('#')
end part1

def part2(input: String): Long =
  val (prior, (iter, grid)) = Iterator
    .iterate((input.linesv, 0, Map.empty[Vector[String], Int])): (grid, iter, seen) =>
      val next = grid.step
      (next, iter + 1, seen + (grid -> iter))
    .findMap: (grid, iter, seen) =>
      seen.get(grid).strengthR(iter -> grid)
  val result                = Iterator.iterate(grid)(_.step).nth((1_000_000_000 - prior) % (iter - prior))
  result.countC('|') * result.countC('#')
end part2

extension (self: Vector[String])
  def step: Vector[String] =
    self.gridMap:
      case ('.', p) if p.allNeighbours.count(self.is(_, '|')) >= 3                                          => '|'
      case ('|', p) if p.allNeighbours.count(self.is(_, '#')) >= 3                                          => '#'
      case ('#', p) if !p.allNeighbours.exists(self.is(_, '#')) || !p.allNeighbours.exists(self.is(_, '|')) => '.'
      case (c, _)                                                                                           => c
