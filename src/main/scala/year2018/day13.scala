package org.merlin.aoc
package year2018.day13

import lib.{*, given}

@main def part1(): Unit =
  println(part1(sample1))
  println(part1(actual))

@main def part2(): Unit =
  println(part2(sample2))
  println(part2(actual))

val sample1: String = load("sample1.txt")
val sample2: String = load("sample2.txt")
val actual: String  = load("actual.txt")

def part1(input: String): String =
  val (carts, grid) = input.parse
  Iterator
    .iterate(0 -> carts): (index, carts) =>
      if index == carts.size then (0, carts.sortBy(_._1.swap))
      else (index + 1, carts.updatedWith(index)(grid.moveCart))
    .findMap: (_, carts) =>
      carts.map(_.head).toBag.find(_._2 == 2).map(_._1.toList.mkString(","))
end part1

def part2(input: String): String =
  val (carts, grid) = input.parse
  Iterator
    .iterate(0 -> carts): (index, carts) =>
      if index == carts.size then (0, carts.sortBy(_._1.swap))
      else
        val moved = carts.updatedWith(index)(grid.moveCart)
        moved.map(_.head).toBag.find(_._2 == 2) match
          case Some((crash, _)) =>
            val first = moved.indexWhere(_.head == crash)
            (if first < index then index - 1 else index, moved.filter(_.head != crash))
          case _                => (1 + index, moved)
    .findMap: (idx, carts) =>
      Option.when(idx == 1 && carts.size == 1)(carts.head._1.toList.mkString(","))
end part2

extension (self: Vector[String])
  def moveCart(pos: Vec2, dir: Vec2, count: Int): (Vec2, Vec2, Int) =
    val nextPos              = pos + dir
    val (nextDir, nextCount) = self(nextPos) match
      case '/'  => (if dir.y == 0 then dir.ccw else dir.cw, count)
      case '\\' => (if dir.y == 0 then dir.cw else dir.ccw, count)
      case '+'  => (if count == 0 then dir.ccw else if count == 2 then dir.cw else dir, (1 + count) % 3)
      case _    => (dir, count)
    (nextPos, nextDir, nextCount)

extension (self: String)
  def parse: (Vector[((Int, Int), (Int, Int), Int)], Vector[String]) =
    val grid  = self.linesv
    val carts = grid.gridIterator.flatMap: (pos, char) =>
      Dir.get(char).map((pos, _, 0))
    (carts, carts.foldLeft(grid)((g, c) => g.updated(c.head, '.')))
