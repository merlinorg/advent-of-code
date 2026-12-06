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
  Queue.unfold((start, start.swap)): (idMap, locMap) =>
    Either.when((correct.keySet + target).forall(idMap.contains))(idMap(target)):
      // Options exist to sort by min distance to desired locations but performance is fine
      val (id, loc)   = idMap
        .first: (key, loc) =>
          graph(key).size != loc.neighbours.count(locMap.contains)
      val connections = graph(id).filterNot(idMap.contains)
      val adjacent    = loc.neighbours.filterNot(locMap.contains)
      connections
        .foldLeft(Vector((adjacent, idMap, locMap))): (acc, id2) =>
          for
            (remaining, idMap, locMap) <- acc
            loc2                       <- remaining
            if correct.isIf(id2, loc2) && graph(id2).forall: id3 =>
              idMap.get(id3).forall(loc2.neighbours.contains)
          yield (remaining - loc2, idMap + (id2 -> loc2), locMap + (loc2 -> id2))
        .map(_.tail)
end part2

extension (self: String)
  def parse: Map[Int, Vector[Int]] =
    self.linesv
      .flatMap:
        case s"${I(head)}-${tail}" =>
          tail.integers.strengthL(head) ++ tail.integers.strengthR(head)
      .toMultimap
