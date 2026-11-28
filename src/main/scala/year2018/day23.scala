package org.merlin.aoc
package year2018.day23

import lib.{*, given}
import lib.map.*
import lib.queue.*

@main def part1(): Unit =
  println(part1(sample1))
  println(part1(actual))

@main def part2(): Unit =
  println(part2(sample2))
  println(part2(actual))

val sample1: String = load("sample1.txt")
val sample2: String = load("sample2.txt")
val actual: String  = load("actual.txt")

def part1(input: String): Int =
  val bots      = input.parse
  val (best, r) = bots.maxBy(_._2)
  bots.count: (pos, _) =>
    (best |-| pos) <= r
end part1

def part2(input: String): Long =
  val bots       = input.parse
  val (min, max) = bots.map(_._1).flatMap(_.toSet).rangeMap(identity)
  val size       = 2 << (Math.log(max - min) / Math.log(2)).toInt
  PriorityQueue.unfold[Box, Int](((min, min, min), size, bots.size)): (pos, size, _) =>
    Either.when(size == 1)(pos |-| Origin3D):
      val size2 = size / 2
      for
        x    <- 0 to size2 by size2
        y    <- 0 to size2 by size2
        z    <- 0 to size2 by size2
        pos2  = (pos.x + x, pos.y + y, pos.z + z)
        count = bots.count((b, r) => distToBox(b, pos2, size2) <= r)
      yield (pos2, size2, count)
end part2

type Bot = (Vec3, Int)

extension (self: String)
  def parse: Vector[Bot] =
    self.linesv.collect:
      case s"pos=<${I(x)},${I(y)},${I(z)}>, r=${I(r)}" => ((x, y, z), r)
end extension

def distToBox(bot: Vec3, box: Vec3, size: Int): Int =
  def axis(v: Int, l: Int) = if v < l then l - v else if v >= l + size then v - (l + size - 1) else 0
  axis(bot.x, box.x) + axis(bot.y, box.y) + axis(bot.z, box.z)

type Box = (Vec3, Int, Int) // position, size, upper bound on count of bots
given Priority[Box] = Priority.most(_._3)

// unused.. unhelpful
def part2x(input: String): Unit =
  val bots      = input.parse
  val connected = bots
    .cross(bots)
    .filter:
      case ((p0, r0), (p1, r1)) =>
        (p0 != p1) && ((p0 |-| p1) <= r1 + r0)
    .toSet

  val graph = connected.foldLeft(Map.empty[Bot, Set[Bot]]):
    case (map, (b0, b1)) => map.union(b0, b1)

  def bronKerbosch(r: Set[Bot], p: Set[Bot], x: Set[Bot]): Set[Set[Bot]] =
    if p.isEmpty && x.isEmpty then Set(r)
    else if p.isEmpty then Set.empty
    else
      val pivot  = (p | x).maxBy(v => (p & graph(v)).size)
      val result = p.iterator
        .filterNot(graph(pivot))
        .foldLeft((p, x, Set.empty[Set[Bot]])):
          case ((p, x, res), v) =>
            val neighbours = graph(v)
            val result     = bronKerbosch(r + v, p & neighbours, x & neighbours)
            ((p - v, x + v, res ++ result))
      result._3

  val maximalCliques = bronKerbosch(Set.empty, bots.toSet, Set.empty)

  val maximalClique = maximalCliques.maxBy(_.size)

  println(maximalClique.size)
end part2x
