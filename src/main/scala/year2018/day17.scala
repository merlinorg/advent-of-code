package org.merlin.aoc
package year2018.day17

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
  val (world, flow) = solve(input.parse)
  (flow ++ world.filter(_._2 == '~').keys).size
end part1

def part2(input: String): Long =
  solve(input.parse).world.count(_._2 == '~')
end part2

def solve(world: Map[Vec2, Char]): (world: Map[Vec2, Char], flow: Set[Vec2]) =
  val (top, bottom) = world.keys.rangeMap(_.y)
  val origin        = (500, top - 1)
  Iterator
    .iterate((List.empty[Vec2], world, Set.empty[Vec2])):
      case (Nil, world, flow)          =>
        (List(origin), world, flow)
      case (head :: tail, world, flow) =>
        val moved = head + South
        if moved.y > bottom then (tail, world, flow)
        else if !world.contains(moved) then (moved :: tail, world, flow + moved)
        else
          val (ld, left)  = Iterator
            .iterate(head)(_ + West)
            .findMap: p =>
              val down = !world.contains(p + South)
              Option.when(world.contains(p + West) || down)(down -> p)
          val (rd, right) = Iterator
            .iterate(head)(_ + East)
            .findMap: p =>
              val down = !world.contains(p + South)
              Option.when(world.contains(p + East) || down)(down -> p)
          if ld || rd then (Option.when(ld)(left) ?: Option.when(rd)(right) ?: tail, world, flow ++ (left to right))
          else (tail, world ++ (left to right).toVector.strengthR('~'), flow)
        end if
    .filter(_._1.isEmpty)
    .slidingPairs
    .findMap:
      case ((_, w0, f0), (_, w1, f1)) =>
        Option.when(w0 == w1 && f0 == f1)(w1, f1)
end solve

extension (self: String)
  def parse: Map[Vec2, Char] =
    self.linesv
      .collect:
        case s"x=${I(x)}, y=${I(y0)}..${I(y1)}" => (y0 to y1).strengthL(x)
        case s"y=${I(y)}, x=${I(x0)}..${I(x1)}" => (x0 to x1).strengthR(y)
      .flatten
      .mapToC('#')
