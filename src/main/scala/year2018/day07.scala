package org.merlin.aoc
package year2018.day07

import lib.{*, given}
import lib.map.*

@main def part1(): Unit =
  println(part1(sample))
  println(part1(actual))

@main def part2(): Unit =
  println(part2(sample))
  println(part2(actual))

val sample: String = load("sample.txt")
val actual: String = load("actual.txt")

def part1(input: String): String =
  Iterator
    .unfold(input.parse.predecessors): graph =>
      val cOpt = graph.filter(_._2.isEmpty).keys.minOption
      cOpt.map: c =>
        c -> (graph - c).view.mapValues(_ - c).toMap
    .mkString
end part1

def part2(input: String): Long =
  val graph             = input.parse.predecessors
  val (parallel, delta) = if graph.size == 6 then (2, 0) else (5, 60)
  Iterator
    .unfold(graph -> Map.empty[Char, Int]): (graph, workers) =>
      val amount            = workers.values.minOption.getOrElse(0)
      val (done, remaining) = workers.map((c, n) => (c, n - amount)).partition(_._2 == 0)
      val finished          = done.map(_._1)
      val newGraph          = (graph -- finished).view.mapValues(_ -- finished).toMap
      val nextChars         =
        newGraph.filter(_._2.isEmpty).keys.filterNot(remaining.contains).toVector.sorted.take(parallel - remaining.size)
      val newWorkers        = remaining ++ nextChars.mapTo(c => delta + 1 + c - 'A')
      Option.unless(graph.isEmpty):
        amount -> (newGraph -> (remaining ++ newWorkers))
    .sum
end part2

extension (self: String)
  def parse: Vector[(Char, Char)] =
    self.linesv.collect:
      case s"Step ${C(before)} must be finished before step ${C(after)} can begin." => before -> after

extension (self: Vector[(Char, Char)])
  def predecessors: Map[Char, Set[Char]] =
    val graph = self.foldLeft(Map.empty[Char, Set[Char]]):
      case (map, (before, after)) => map.union(after, before)
    graph.values.flatten.mapToC(Set.empty) ++ graph
