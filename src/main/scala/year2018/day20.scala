package org.merlin.aoc
package year2018.day20

import lib.{*, given}
import lib.map.*

@main def part1(): Unit =
  println(part1(sample))
  println(part1(actual))

@main def part2(): Unit =
  println(part2(actual))

val sample: String = load("sample.txt")
val actual: String = load("actual.txt")

def part1(input: String): Long =
  val graph = input.parse
  graph.keys.maxMap: dst =>
    shortestPath(Origin, _ == dst, graph).cata(_.size - 1, 0)
end part1

def part2(input: String): Long =
  val graph = input.parse
  graph.keys.count: dst =>
    shortestPath(Origin, _ == dst, graph).cata(_.size - 1, 0) >= 1000
end part2

extension (self: String)
  def parse: Map[Vec2, Set[Vec2]] =
    self.slice(1, self.length - 1).parseSequence.graph

  def parseChoice: Regex =
    val regexes = Iterator
      .iterate((0, 0, 0, Vector.empty[Regex])): (start, index, depth, regexes) =>
        if index == self.length || depth == 0 && self.isC(index, '|') then
          (index + 1, index + 1, depth, regexes :+ self.slice(start, index).parseSequence)
        else if self.isC(index, '(') then (start, index + 1, depth + 1, regexes)
        else if self.isC(index, ')') then (start, index + 1, depth - 1, regexes)
        else (start, index + 1, depth, regexes)
      .findMap: (start, _, _, regexes) =>
        Option.when(start >= self.length)(regexes)
    if regexes.size == 1 then regexes.head else Regex.Choice(regexes)
  end parseChoice

  def parseSequence: Regex =
    val regexes = Iterator
      .iterate((0, 0, 0, Vector.empty[Regex])): (start, index, depth, regexes) =>
        if index == self.length || depth == 0 && self.isC(index, '(') then
          (
            index + 1,
            index + 1,
            depth + (if self.isC(index, '(') then 1 else 0),
            regexes ++ self.slice(start, index).map(Regex.Const.apply),
          )
        else if self.isC(index, '(') then (start, index + 1, depth + 1, regexes)
        else if depth == 1 && self.isC(index, ')') then
          (index + 1, index + 1, depth - 1, regexes :+ self.slice(start, index).parseChoice)
        else if self.isC(index, ')') then (start, index + 1, depth - 1, regexes)
        else (start, index + 1, depth, regexes)
      .findMap: (start, _, _, regexes) =>
        Option.when(start >= self.length)(regexes)
    if regexes.size == 1 then regexes.head else Regex.Sequence(regexes)
  end parseSequence
end extension

extension (self: Regex)
  def graph: Map[Vec2, Set[Vec2]] =
    def loop(regex: Regex, pos: Set[Vec2], map: Set[(Vec2, Vec2)]): (Set[Vec2], Set[(Vec2, Vec2)]) = regex match
      case Regex.Const(c)    =>
        val dir = Dir(c)
        (pos.map(_ + dir), map ++ pos.fproduct(_ + dir))
      case Regex.Sequence(v) =>
        v.foldLeft((pos, map)):
          case ((pos, map), regex) =>
            loop(regex, pos, map)
      case Regex.Choice(v)   =>
        val choices = v.map: r =>
          loop(r, pos, map)
        choices.tail.foldLeft(choices.head):
          case ((s0, m0), (s1, m1)) =>
            (s0 ++ s1, m0 ++ m1)

    val doors = loop(self, Set(Origin), Set.empty)._2

    doors.foldLeft(Map.empty[Vec2, Set[Vec2]]):
      case (graph, (x, y)) =>
        graph.union(x, y).union(y, x)
  end graph
end extension

enum Regex:
  case Const(c: Char)                   extends Regex
  case Sequence(regexes: Vector[Regex]) extends Regex
  case Choice(regexes: Vector[Regex])   extends Regex
