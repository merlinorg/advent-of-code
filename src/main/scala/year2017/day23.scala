package org.merlin.aoc
package year2017.day23

import lib.{*, given}
import Op.*

@main def part1(): Unit =
  println(part1(actual))

@main def part2(): Unit =
  println(part2(actual))

val actual: String = load("actual.txt")

def part1(input: String): Long =
  given program: Vector[Op] = input.parse
  Iterator
    .iterate(Computer(0, Map.empty, 0))(exec1)
    .findMap: cpu =>
      Option.when(cpu.pc >= program.size)(cpu.mul)
end part1

def exec1(cpu: Computer)(using program: Vector[Op]): Computer =
  program(cpu.pc) match
    case Set(x, y) => cpu.jmp(1).set(x, cpu.get(y))
    case Sub(x, y) => cpu.jmp(1).set(x, cpu.get(x) - cpu.get(y))
    case Mul(x, y) => cpu.jmp(1).set(x, cpu.get(x) * cpu.get(y)).inc()
    case Jnz(x, y) => cpu.jmp(if cpu.get(x) != 0 then cpu.get(y).toInt else 1)

def part2(input: String): Long =
  // var x = 0
  // var A = 1L
  // var B = 107900L
  // var C = 124900L
  // var D = 0L
  // var E = 0L
  // var F = 0L
  // var G = 1L
  // var H = 0L
  // while B != C do
  //   F = 1
  //   D = 2
  //   while D != B do
  //     E = 2
  //     while E != B do
  //       if D * E == B then
  //         F = 0
  //       end if
  //       E += 1
  //     end while
  //     D += 1
  //   end while
  //   // if B is prime then H +=1
  //   // count non-primes between B & C by 17
  //   if F == 0 then
  //     H += 1
  //   end if
  //   B += 17
  // end while

  (107900 to 124900 by 17).count(nonPrime)
end part2

def nonPrime(x: Int): Boolean =
  (2 to Math.sqrt(x).toInt).exists: p =>
    x % p == 0

case class Computer(pc: Int, registers: Map[Char, Long], mul: Int):
  def get(c: Char | Long) = c match
    case c: Char => registers.getOrElse(c, 0L)
    case o: Long => o

  def jmp(n: Int): Computer = copy(pc = pc + n)

  def set(c: Char, v: Long): Computer = copy(registers = registers.updated(c, v))

  def inc(): Computer = copy(mul = mul + 1)
end Computer

extension (self: String)
  def parse: Vector[Op] =
    self.linesv.collect:
      case s"set ${C(x)} ${CL(y)}"  => Set(x, y)
      case s"sub ${C(x)} ${CL(y)}"  => Sub(x, y)
      case s"mul ${C(x)} ${CL(y)}"  => Mul(x, y)
      case s"jnz ${CL(x)} ${CL(y)}" => Jnz(x, y)
      case o                        => throw Error(o)
end extension

object CL:
  def unapply(string: String): Option[Char | Long] =
    if string.head.isLetter then C.unapply(string) else L.unapply(string)

enum Op:
  case Set(x: Char, y: Char | Long)
  case Sub(x: Char, y: Char | Long)
  case Mul(x: Char, y: Char | Long)
  case Jnz(x: Char | Long, y: Char | Long)
