package org.merlin.aoc
package year2017.day09

import lib.{*, given}
import Node.*

@main def part1(): Unit =
  println(part1(sample))
  println(part1(actual))

@main def part2(): Unit =
  println(part2(sample))
  println(part2(actual))

val sample: String = load("sample.txt")
val actual: String = load("actual.txt")

def part1(input: String): Long =
  def score(node: Node, depth: Int): Int = node match
    case Garbage(_)      => 0
    case Group(children) => depth + children.sumMap(score(_, depth + 1))
  score(input.parse, 1)
end part1

def part2(input: String): Long =
  def score(node: Node, depth: Int): Int = node match
    case Garbage(text)   => text.length
    case Group(children) => children.sumMap(score(_, depth + 1))
  score(input.parse, 1)
end part2

extension (self: String)
  def parse: Node =
    Iterator
      .iterate((0, Vector.empty[Group])): (index, stack) =>
        self(index) match
          case '{' =>
            (index + 1, Group(Vector.empty) +: stack)
          case '<' =>
            val (next, _, garbage) = Iterator
              .iterate((index + 1, false, "")): (index, skip, acc) =>
                if skip then (index + 1, false, acc)
                else if self(index) == '!' then (index + 1, true, acc)
                else (index + 1, false, acc + self(index))
              .findFirst: (index, skip, _) =>
                !skip && self(index) == '>'
            (next + 1, stack.updatedWith(0)(_ + Garbage(garbage)))
          case '}' =>
            val (head, tail) = stack.split1
            (index + 1, tail.updatedWith(0)(_ + head))
          case _   =>
            (index + 1, stack)
      .findMap: (index, stack) =>
        Option.when(index == self.length - 1)(stack.head)
end extension

enum Node:
  case Garbage(text: String)
  case Group(children: Vector[Node])

extension (self: Group) def +(n: Node): Group = self.copy(children = self.children :+ n)
