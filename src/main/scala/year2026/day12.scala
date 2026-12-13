package org.merlin.aoc
package year2026.day12

import lib.{*, given}
import lib.queue.*
import scala.annotation.targetName

@main def part1(): Unit =
  println(part1(sample))
  println(part1(actual))

val sample: String = load("sample.txt")
val actual: String = load("actual.txt")

def part1(input: String): Long =
  val rooms = input.parse
  val size  = rooms('T').recursive.height

  val mundaneDistances = rooms.view.mapValues(_.mundane.mundaneDistances).toMap
  Iterator
    .iterate((size.toLong, mundaneDistances)): (scale, subDistances) =>
      val distances = rooms.view.mapValues: (recursive, _) =>
        recursive.recursiveDistances(scale, subDistances)
      (scale * size, distances.toMap)
    .nthMap(9): (_, distances) =>
      distances('T')
    .filter: (entrance, _, exit, _, _) =>
      entrance == West && exit == East
    .minMap: (_, _, _, _, distance) =>
      distance
end part1

type Row = (door: Vec2, location: Vec2L, exit: Vec2, exitLocation: Vec2L, distance: Long)

extension (self: Vector[String])
  def mundaneDistances: Vector[Row] =
    val size    = self.size
    val portals = allEdges.filter: (_, location) =>
      self.is(location, '.')
    for
      (entrance, location) <- portals
      distances             = floodfillDist(location, _.neighbours.filter(self.is(_, '.')))
      (exit, exitLocation) <- portals if exit != entrance
      distance             <- distances.get(exitLocation)
    yield (entrance, location * 1L, exit, exitLocation * 1L, distance.toLong)

  def recursiveDistances(scale: Long, subDistances: Map[Char, Vector[Row]]): Vector[Row] =
    val size      = self.size
    val entrances = for
      (direction, edge)             <- allEdges.toSet
      (entrance, location, _, _, _) <- subDistances(self(edge)) if entrance == direction
    yield (direction, location + (edge * scale))
    entrances.toVector.flatMap: (door, location) =>
      val dists = PriorityQueue.explore((0L, door, location))(using Priority.least(_._1, _._3)): (dist, door, loc) =>
        val div   = ((loc._1 / scale).toInt, (loc._2 / scale).toInt)
        val mod   = (loc._1 % scale, loc._2 % scale)
        val moves = subDistances(self(div))
          .filter(_.location == mod)
          .map: (door, location, exit, exitLocation, distance) =>
            (dist + distance, exit, exitLocation + div * scale)
        val leave = Option((dist + 1, door.negate, loc + door)).filter: (_, _, loc) =>
          loc._1 >= 0 && loc._2 >= 0 && loc._1 < scale * size && loc._2 < scale * size
        moves ++ leave
      for
        (exit, exitLocation) <- entrances if location != exitLocation
        distance             <- dists.get(exitLocation)
      yield (door, location, exit, exitLocation, distance)
  end recursiveDistances

  def allEdges: Vector[(Vec2, Vec2)] =
    val size = self.size
    for
      dir     <- CardinalDirections
      i       <- 0 until size
      location = (if dir.x == 1 then size - 1 else dir.y.abs * i, if dir.y == 1 then size - 1 else dir.x.abs * i)
    yield (dir, location)
end extension

type Vec2L = (Long, Long)

extension (self: Vec2) def *(scale: Long): Vec2L = (self.x * scale, self.y * scale)

extension (self: Vec2L)
  @targetName("plusI") def +(v: Vec2): Vec2L  = (self._1 + v.x, self._2 + v.y)
  @targetName("plusL") def +(v: Vec2L): Vec2L = (self._1 + v._1, self._2 + v._2)

extension (self: String)
  def parse: Map[Char, (recursive: Vector[String], mundane: Vector[String])] =
    self.linesv.chunks
      .grouped(3)
      .toVector
      .mapToMap: group =>
        val s"Room \"${C(name)}\":" = group.head.head.runtimeChecked
        name -> (group(1), group(2))
