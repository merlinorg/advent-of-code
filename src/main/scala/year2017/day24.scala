package org.merlin.aoc
package year2017.day24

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
  input.parse.bridgerator.last(_._1.maxMap(_._2))

def part2(input: String): Long =
  input.parse.bridgerator.last(_._1.max._2)

def part2Alt(input: String): Long =
  def loop(position: Int, strength: (Int, Int), components: Components): (Int, Int) =
    components.get(position) match
      case None          => strength
      case Some(options) =>
        options
          .map: next =>
            loop(next, (strength._1 + 1, strength._2 + position + next), components.without(position, next))
          .max
  loop(0, (0, 0), input.parse)._2
end part2Alt

extension (self: Components)
  def bridgerator: Iterator[(Set[(Int, Int)], Vector[(Int, (Int, Int), Components)])] =
    Iterator.iteropt((Set.empty[(Int, Int)], Vector((0, (0, 0), self)))): (results, bridges) =>
      bridges.headOption.map: (position, strength, components) =>
        components
          .get(position)
          .fold((results + strength, bridges.tail)): options =>
            val nexts = options.map: next =>
              (next, (strength._1 + 1, strength._2 + position + next), components.without(position, next))
            (results, nexts ++ bridges.tail)
end extension

type Components = Map[Int, Vector[Int]]

extension (self: Components)
  def without(from: Int, to: Int): Components =
    self
      .updatedWith(from)(_.map(_ - to).filter(_.nonEmpty))
      .updatedWith(to)(_.map(_ - from).filter(_.nonEmpty))

extension (self: String)
  def parse: Components =
    self.linesv
      .collect:
        case s"${I(a)}/${I(b)}" => Vector((a -> b), (b -> a))
      .flatten
      .toMultimap
