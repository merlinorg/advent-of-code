package org.merlin.aoc
package year2018.day16

import lib.{*, given}

@main def part1(): Unit =
  println(part1(sample))
  println(part1(actual))

@main def part2(): Unit =
  println(part2(actual))

val sample: String = load("sample.txt")
val actual: String = load("actual.txt")

def part1(input: String): Long =
  val (samples, _) = input.parse
  samples.count: (before, stmt, after) =>
    val matches = Op.values.count: op =>
      op.apply(stmt(1), stmt(2), stmt(3))(before) == after
    matches >= 3
end part1

def part2(input: String): Long =
  val (samples, program)                                                                  = input.parse
  val opMap                                                                         = samples.foldLeft((0 until 16).mapToC((0 until 16).toSet)):
    case (opMap, (before, stmt, after)) =>
      Op.values.zipWithIndex.foldLeft(opMap):
        case (opMap, (op, index)) =>
          if op.apply(stmt(1), stmt(2), stmt(3))(before) == after then opMap
          else opMap + (index -> (opMap(index) - stmt(0)))
  def loop(opMap: Map[Int, Set[Int]], result: Map[Int, Op]): Option[Map[Int, Op]] =
    opMap.minByOption(_._2.size) match
      case None              => Some(result)
      case Some((op, codes)) =>
        codes.findMapOpt: code =>
          val rest = opMap.view.mapValues(_ - code).toMap - op
          loop(rest, result + (code -> Op.values(op)))

  val ops = loop(opMap, Map.empty).get
  val result = program.foldLeft(Vector(0, 0, 0, 0)): (registers, stmt) =>
    ops(stmt(0)).apply(stmt(1), stmt(2), stmt(3))(registers)

  result(0)
end part2

extension (self: String)
  def parse: (Vector[(Registers, Vector[Int], Registers)], Vector[Vector[Int]]) =
    val chunks  = self.linesv.chunks
    val samples = chunks
      .dropRight(1)
      .collect:
        case Vector(before, op, after) => (before.integers, op.integers, after.integers)
    (samples, chunks.last.map(_.integers))

type Registers = Vector[Int]

enum Op(val apply: (Int, Int, Int) => (Registers) => Registers):
  case Addr extends Op((a, b, c) => r => r.updated(c, r(a) + r(b)))
  case Addi extends Op((a, b, c) => r => r.updated(c, r(a) + b))
  case Mulr extends Op((a, b, c) => r => r.updated(c, r(a) * r(b)))
  case Muli extends Op((a, b, c) => r => r.updated(c, r(a) * b))
  case Banr extends Op((a, b, c) => r => r.updated(c, r(a) & r(b)))
  case Bani extends Op((a, b, c) => r => r.updated(c, r(a) & b))
  case Borr extends Op((a, b, c) => r => r.updated(c, r(a) | r(b)))
  case Bori extends Op((a, b, c) => r => r.updated(c, r(a) | b))
  case Setr extends Op((a, _, c) => r => r.updated(c, r(a)))
  case Seti extends Op((a, _, c) => r => r.updated(c, a))
  case Gtir extends Op((a, b, c) => r => r.updated(c, if a > r(b) then 1 else 0))
  case Gtri extends Op((a, b, c) => r => r.updated(c, if r(a) > b then 1 else 0))
  case Gtrr extends Op((a, b, c) => r => r.updated(c, if r(a) > r(b) then 1 else 0))
  case Eqir extends Op((a, b, c) => r => r.updated(c, if a == r(b) then 1 else 0))
  case Eqri extends Op((a, b, c) => r => r.updated(c, if r(a) == b then 1 else 0))
  case Eqrr extends Op((a, b, c) => r => r.updated(c, if r(a) == r(b) then 1 else 0))
end Op
