package org.merlin.aoc
package year2026.day12

import lib.{*, given}
import lib.queue.*

@main def part1(): Unit =
  println(part1(sample))
  println(part1(actual))

val sample: String = load("sample.txt")
val actual: String = load("actual.txt")

def part1(input: String): Long =
  val rooms  = input.parse
  val (w, h) = rooms('T').recursive.dimensions
  val exits  = Map(North -> (w / 2, 0), South -> (w / 2, h - 1), East -> (w - 1, h / 2), West -> (0, h / 2))

  val mundaneDistances = for
    (room, (_, mundane)) <- rooms
    (door, location)     <- exits
    distances             = floodfillDist(location, _.neighbours.filter(mundane.is(_, '.')))
    (exit, exitLocation) <- exits
    distance             <- distances.get(exitLocation)
  yield (room, door, exit) -> distance.toLong

  Iterator
    .iterate(mundaneDistances.toMap): distances =>
      val recursiveDistances = for
        (room, (recursive, _)) <- rooms
        (door, location)       <- exits
        newDistances            = distancesF(location, door, distances, recursive)
        (exit, exitLocation)   <- exits
        distance               <- newDistances.get((exitLocation, exit))
      yield (room, door, exit) -> distance.toLong
      recursiveDistances.toMap
    .nthMap(9): solutions =>
      solutions(('T', West, East))
end part1

def distancesF(
  location: Vec2,
  door: Vec2,
  subDistances: Map[(Char, Vec2, Vec2), Long],
  recursive: Vector[String],
): Map[(Vec2, Vec2), Long] =
  import scala.collection.mutable
  val distances                      = mutable.Map.empty[(Vec2, Vec2), Long]
  given Ordering[(Long, Vec2, Vec2)] = Ordering.by[(Long, Vec2, Vec2), Long](_._1).reverse
  PriorityQueue.explore((0L, location, door)): (distance, location, door) =>
    if distances.get((location, door)).exists(_ <= distance) then Nil
    else
      distances.update((location, door), distance)
      val moves = for
        exit         <- CardinalDirections
        exitDistance <- subDistances.get((recursive(location), door, exit))
      yield (distance + exitDistance, location, exit)
      val leave = Option((distance + 1, location + door, door.negate))
        .filter(_._2 >=< recursive.dimensions)
      moves ++ leave
  distances.toMap
end distancesF

extension (self: String)
  def parse: Map[Char, (recursive: Vector[String], mundane: Vector[String])] =
    self.linesv.chunks
      .grouped(3)
      .toVector
      .mapToMap: group =>
        val s"Room \"${C(name)}\":" = group.head.head.runtimeChecked
        name -> (group(1), group(2))
