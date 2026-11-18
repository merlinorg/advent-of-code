package org.merlin.aoc
package year2018.day04

import lib.{*, given}
import lib.map.*
import java.time.LocalDateTime

@main def part1(): Unit =
  println(part1(sample))
  println(part1(actual))

@main def part2(): Unit =
  println(part2(sample))
  println(part2(actual))

val sample: String = load("sample.txt")
val actual: String = load("actual.txt")

def part1(input: String): Long =
  val (id, counts) = input.parse.ordered.sleeps.byGuard.maxBy(_._2.values.sum)
  id * counts.maxBy(_._2)._1
end part1

def part2(input: String): Long =
  val (id, counts) = input.parse.ordered.sleeps.byGuard.maxBy(_._2.values.max)
  id * counts.maxBy(_._2)._1
end part2

type Event  = Long | "falls asleep" | "wakes up"
type Record = (time: LocalDateTime, event: Event)
type Sleep  = (id: Long, from: LocalDateTime, to: LocalDateTime)

extension (self: String)
  def parse: Vector[Record] =
    self.linesv.collect:
      case s"${LDT(time)} falls asleep"                 => time -> "falls asleep"
      case s"${LDT(time)} wakes up"                     => time -> "wakes up"
      case s"${LDT(time)} Guard #${L(id)} begins shift" => time -> id

extension (self: Vector[Record])
  def ordered: Vector[Record] =
    self.sortBy(_.time) :+ (LocalDateTime.now -> -1L)

  def sleeps: Vector[Sleep] =
    self
      .foldLeft(Option.empty[(Long, Option[LocalDateTime])] -> Vector.empty[Sleep]):
        case ((Some((guard, _)), spans), (time, "falls asleep"))         =>
          Some(guard -> Some(time)) -> spans
        case ((Some((guard, Some(start))), minutes), (time, "wakes up")) =>
          Some(guard -> None) -> (minutes :+ (guard, start, time))
        case ((Some((guard, Some(start))), minutes), (time, id: Long))   =>
          Some(id -> None) -> (minutes :+ (guard, start, start.plusHours(1).withMinute(0)))
        case ((_, spans), (time, id: Long))                              =>
          Some(id -> None) -> spans
        case (o, _)                                                      => o
      ._2
  end sleeps
end extension

extension (self: Vector[Sleep])
  def byGuard: Map[Long, Map[Int, Int]] =
    self.foldLeft(Map.empty[Long, Map[Int, Int]]):
      case (minutes, (guard, start, end)) =>
        (start to end).foldLeft(minutes): (minutes, time) =>
          minutes.updatedWith(guard):
            case None      => Some(Map(time.getMinute -> 1))
            case Some(map) => Some(map.plus(time.getMinute, 1))

object LDT:
  def unapply(s: String): Option[LocalDateTime] = s match
    case s"[${I(year)}-${I(month)}-${I(day)} ${I(hour)}:${I(minute)}]" =>
      Some(LocalDateTime.of(year, month, day, hour, minute))

extension (self: LocalDateTime)
  infix def to(end: LocalDateTime): Seq[LocalDateTime] =
    Iterator.iterate(self)(_.plusMinutes(1)).takeUntil(_ == end).toSeq
