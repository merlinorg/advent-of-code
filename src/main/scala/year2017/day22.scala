package org.merlin.aoc
package year2017.day22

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
  val grid  = input.linesv
  val state = grid.gridIndices('#')
  Iterator
    .iterate((grid.center, North, state, 0)): (pos, dir, state, count) =>
      if state(pos) then (pos + dir.cw, dir.cw, state - pos, count)
      else (pos + dir.ccw, dir.ccw, state + pos, count + 1)
    .nthMap(10000)(_._4)

def part2(input: String): Long =
  val grid  = input.linesv
  val state = grid.gridIndices('#').mapToC(2)
  Iterator
    .iterate((grid.center, North, state, 0)): (pos, dir, state, count) =>
      val cur  = state.getOrElse(pos, 0)
      val dir2 = if cur == 0 then dir.ccw else if cur == 2 then dir.cw else if cur == 3 then dir.cw.cw else dir
      (pos + dir2, dir2, state.updated(pos, (cur + 1) % 4), if cur == 1 then count + 1 else count)
    .nthMap(10_000_000)(_._4)
