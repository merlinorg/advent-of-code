package org.merlin.aoc
package year2023
package day19

import lib.io.{*, given}
import lib.legacy.{*, given}
import scala.annotation.tailrec
import scala.collection.immutable.NumericRange

@main def part1(): Unit =
  println(part1(sample))
  println(part1(actual))

@main def part2(): Unit =
  println(part2(sample))
  println(part2(actual))

val sample: Vector[String] = loadv("sample.txt")
val actual: Vector[String] = loadv("actual.txt")

private type Rating = 'a' | 'x' | 's' | 'm'

private type WorkflowName = String
private val Accept = "A"
private val Reject = "R"
private val In     = "in"

private type Part  = Map[Rating, Long]
private type Parts = Map[Rating, NumericRange[Long]]

extension (self: Char)
  private def toRating: Rating = self match
    case rating: Rating => rating

// a rule defines to which workflow a part goes, optionally based on a condition

private sealed trait Rule:
  def next: WorkflowName
  def matches(values: Part): Boolean

private final case class TerminalRule(next: WorkflowName) extends Rule:
  def matches(values: Part): Boolean = true

private final case class ConditionalRule(rating: Rating, less: Boolean, value: Long, next: WorkflowName) extends Rule:
  def matches(values: Part): Boolean = if less then values(rating) < value else values(rating) > value

// parse the rules and the parts

extension (self: Vector[String])
  private def parse: (Map[WorkflowName, Vector[Rule]], Vector[Part]) =
    self.split.bimap(
      _.mapToMap:
        case s"$name{$workflow}" =>
          name -> workflow.commaSeparated.map:
            case s"$rating<$value:$dest" => ConditionalRule(rating.head.toRating, true, value.toLong, dest)
            case s"$rating>$value:$dest" => ConditionalRule(rating.head.toRating, false, value.toLong, dest)
            case dest                    => TerminalRule(dest),
      _.map:
        case s"{$part}" =>
          part.commaSeparated.mapToMap:
            case s"$rating=$value" => rating.head.toRating -> value.toLong,
    )
end extension

// divides parts according to a rule into which parts go to a new workflow and which continue processing

private def routeParts(parts: Parts, rule: Rule): (Parts, (WorkflowName, Parts)) = rule match
  case TerminalRule(next)                         => Map.empty -> (next -> parts)
  case ConditionalRule(rating, less, limit, next) =>
    val (range, remaining) = if less then parts(rating).splitLess(limit) else parts(rating).splitGreater(limit)
    parts.updated(rating, remaining) -> (next -> parts.updated(rating, range))

// part 1, just thread all the parts through the workflows until they reach A

def part1(lines: Vector[String]): Long =
  val (workflows, parts) = lines.parse

  @tailrec def loop(name: WorkflowName, part: Part): Long = name match
    case Accept   => part.values.sum
    case Reject   => 0
    case workflow => loop(workflows(workflow).find(_.matches(part)).get.next, part)

  parts.sumMap(loop(In, _))
end part1

// part 2, push all the part ranges through the workflows, splitting as necessary, until they reach A

def part2(lines: Vector[String]): Long =
  val (workflows, _) = lines.parse

  def loop(name: WorkflowName, parts: Parts): Long = name match
    case Accept   => parts.values.map(_.range).product
    case Reject   => 0
    case workflow => workflows(workflow).mapS(parts)(routeParts).sumMap(loop)

  loop(In, "amxs".toVector.mapToMap(_.toRating -> (1L until 4001L)))
end part2
