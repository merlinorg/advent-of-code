package org.merlin.aoc
package year2026.day06

import lib.{*, given}
import lib.map.*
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
  minimumDistances(input.parse)
    .minBy: (_, distances) =>
      distances.values.max
    ._1
end part1

def part2(input: String): Vec2 =
  val graph                    = input.parse
  val (start, correct, target) =
    if graph.size == 9 then (Map(1 -> (11, 20)), Map(2 -> (10, 22), 3 -> (12, 20)), 7)
    else (Map(1 -> (47, 30)), Map(2 -> (29, 59), 3 -> (56, 35)), 2026)
  Queue.search((start, start.swap)): (idMap, locMap) =>
    Either.when((correct.keySet + target).forall(idMap.contains))(idMap(target)):
      // Options exist to sort by min distance to desired locations but performance is fine
      // and in fact one has to ponder whether if I just solved for spurs out to the three
      // points, would I prematurely admit a false solution?
      val (id, loc) = idMap.first: (id, loc) =>
        graph(id).size != loc.neighbours.count(locMap.contains)
      for
        id2  <- graph(id).filterNot(idMap.contains).take(1)
        loc2 <- loc.neighbours.filterNot(locMap.contains)
        if correct.isIf(id2, loc2) && graph(id2).forall: id3 =>
          idMap.get(id3).forall(loc2.neighbours.contains)
      yield (idMap + (id2 -> loc2), locMap + (loc2 -> id2))
end part2

extension (self: String)
  def parse: Map[Int, Set[Int]] =
    self.linesv.collectAllToGraph:
      case s"${I(head)}-${tail}" =>
        tail.integers.strengthL(head) ++ tail.integers.strengthR(head)
