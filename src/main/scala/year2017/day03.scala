package org.merlin.aoc
package year2017.day03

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

def part1(input: String): Int =
  val n             = input.toInt
  val (loc, spiral) = Iterator
    .iterate((Origin, East, 1, 1, 1, Map(Origin -> 1))):
      case (loc, dir, count, 0, tot, map)   =>
        (loc, dir.ccw, count, tot / 2 + 1, tot + 1, map)
      case (loc, dir, count, rem, tot, map) =>
        val (next, cnt) = (loc + dir, count + 1)
        (next, dir, cnt, rem - 1, tot, map + (next -> cnt))
    .findMap: (loc, _, count, _, _, map) =>
      Option.when(count == n)(loc -> map)
  PriorityQueue.search((loc, 0, n)): (loc, steps, cost) =>
    Either.when(loc == Origin)(steps):
      for
        n <- loc.neighbours
        c <- spiral.get(n)
      yield (n, steps + 1, cost + c)
end part1

type Thing = (Vec2, Int, Int)
given Priority[Thing] = Priority.least(_._3, _._1)

def part2(input: String): Int =
  val n = input.toInt
  Iterator
    .iterate((Origin, East, 1, 1, Map(Origin -> 1))):
      case (loc, dir, 0, tot, map)   =>
        (loc, dir.ccw, tot / 2 + 1, tot + 1, map)
      case (loc, dir, rem, tot, map) =>
        val next = loc + dir
        val cnt  = next.allNeighbours.flatMap(map.get).sum
        (next, dir, rem - 1, tot, map + (next -> cnt))
    .findMap: (loc, _, _, _, map) =>
      map.get(loc).filter(_ > n)
end part2
