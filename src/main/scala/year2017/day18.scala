package org.merlin.aoc
package year2017.day18

import lib.{*, given}
import Op.*

@main def part1(): Unit =
  println(part1(sample1))
  println(part1(actual))

@main def part2(): Unit =
  println(part2(sample2))
  println(part2(actual))

val sample1: String = load("sample1.txt")
val sample2: String = load("sample2.txt")
val actual: String  = load("actual.txt")

def part1(input: String): Long =
  given program: Vector[Op] = input.parse
  Iterator
    .iterate(Computer(0, Map.empty, Vector.empty, 0))(exec1)
    .findMap: cpu =>
      Option.when(cpu.pc >= program.size)(cpu.queue.last)
end part1

def exec1(cpu: Computer)(using program: Vector[Op]): Computer =
  program(cpu.pc) match
    case Snd(x)    => cpu.jmp(1).snd(cpu.get(x))
    case Set(x, y) => cpu.jmp(1).set(x, cpu.get(y))
    case Add(x, y) => cpu.jmp(1).set(x, cpu.get(x) + cpu.get(y))
    case Mul(x, y) => cpu.jmp(1).set(x, cpu.get(x) * cpu.get(y))
    case Mod(x, y) => cpu.jmp(1).set(x, cpu.get(x) % cpu.get(y))
    case Rcv(x)    => cpu.jmp(if cpu.get(x) != 0 then program.size else 1)
    case Jgz(x, y) => cpu.jmp(if cpu.get(x) > 0 then cpu.get(y).toInt else 1)

def part2(input: String): Long =
  given program: Vector[Op] = input.parse
  Iterator
    .iterate((0, 1).map1(p => Computer(0, Map('p' -> p), Vector.empty, 0))): (p0, p1) =>
      exec2.tupled(exec2(p0, p1).swap).swap
    .slidingPairs
    .findMap: (p01, p23) =>
      Option.when(p01 == p23)(p01._2.sent)
end part2

def exec2(p0: Computer, p1: Computer)(using program: Vector[Op]): (Computer, Computer) =
  program(p0.pc) match
    case Snd(x)    => (p0.jmp(1).snd(p0.get(x)), p1)
    case Set(x, y) => (p0.jmp(1).set(x, p0.get(y)), p1)
    case Add(x, y) => (p0.jmp(1).set(x, p0.get(x) + p0.get(y)), p1)
    case Mul(x, y) => (p0.jmp(1).set(x, p0.get(x) * p0.get(y)), p1)
    case Mod(x, y) => (p0.jmp(1).set(x, p0.get(x) % p0.get(y)), p1)
    case Rcv(x)    => p1.rcv.fold((p0, p1))(((y, p1) => (p0.jmp(1).set(x, y), p1)))
    case Jgz(x, y) => (p0.jmp(if p0.get(x) > 0 then p0.get(y).toInt else 1), p1)

case class Computer(pc: Int, registers: Map[Char, Long], queue: Vector[Long], sent: Int):
  def get(c: Char | Long) = c match
    case c: Char => registers.getOrElse(c, 0L)
    case o: Long => o

  def jmp(n: Int): Computer = copy(pc = pc + n)

  def set(c: Char, v: Long): Computer = copy(registers = registers.updated(c, v))

  def snd(n: Long): Computer = copy(queue = queue :+ n, sent = sent + 1)

  def rcv: Option[(Long, Computer)] = queue.headOption.strengthR(copy(queue = queue.tail))
end Computer

extension (self: String)
  def parse: Vector[Op] =
    self.linesv.collect:
      case s"snd ${CL(x)}"          => Snd(x)
      case s"set ${C(x)} ${CL(y)}"  => Set(x, y)
      case s"add ${C(x)} ${CL(y)}"  => Add(x, y)
      case s"mul ${C(x)} ${CL(y)}"  => Mul(x, y)
      case s"mod ${C(x)} ${CL(y)}"  => Mod(x, y)
      case s"rcv ${C(x)}"           => Rcv(x)
      case s"jgz ${CL(x)} ${CL(y)}" => Jgz(x, y)
      case o                        => throw Error(o)
end extension

object CL:
  def unapply(string: String): Option[Char | Long] =
    if string.head.isLetter then C.unapply(string) else L.unapply(string)

enum Op:
  case Snd(x: Char | Long)
  case Set(x: Char, y: Char | Long)
  case Add(x: Char, y: Char | Long)
  case Mul(x: Char, y: Char | Long)
  case Mod(x: Char, y: Char | Long)
  case Rcv(x: Char)
  case Jgz(x: Char | Long, y: Char | Long)
