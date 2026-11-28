package org.merlin.aoc
package year2018.day08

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
  def sum(tree: Tree): Long =
    tree.metadata.sum + tree.children.sumMap(sum)
  sum(input.integers.parse.tree)
end part1

def part2(input: String): Long =
  def sum(tree: Tree): Int =
    if tree.children.isEmpty then tree.metadata.sum
    else
      tree.metadata.sumMap: n =>
        tree.children.get(n - 1).fold(0)(sum)
  sum(input.integers.parse.tree)
end part2

extension (self: Vector[Int])
  def parse: (tree: Tree, tail: Vector[Int]) =
    val (children, rest) = Iterator
      .iterate((Vector.empty[Tree], self.drop(2))): (trees, numbers) =>
        val (tree, rest) = numbers.parse
        (trees :+ tree, rest)
      .nth(self(0))
    Tree(children, rest.take(self(1))) -> rest.drop(self(1))

case class Tree(
  children: Vector[Tree],
  metadata: Vector[Int],
)
