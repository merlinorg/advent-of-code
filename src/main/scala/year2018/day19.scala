package org.merlin.aoc
package year2018.day19

import lib.{*, given}
import year2018.day16.Op

@main def part1(): Unit =
  println(part1(sample))
  println(part1(actual))

@main def part2(): Unit =
  println(part2(actual))

val sample: String = load("sample.txt")
val actual: String = load("actual.txt")

def part1(input: String): Long =
  val (pc, statements) = input.parse
  Iterator
    .iterate(Vector(0, 0, 0, 0, 0, 0)): registers =>
      val (op, a, b, c) = statements(registers(pc))
      op.apply(a, b, c)(registers).updatedWith(pc)(_ + 1)
    .findMap: registers =>
      Option.when(registers(pc) >= statements.size)(registers(0))
end part1

def part2(input: String): Long =
  val r4 = 10551361
  (1 to r4).filter(r4 % _ == 0).sum
end part2

extension (self: String)
  def parse: (Int, Vector[(Op, Int, Int, Int)]) =
    self.linesv.split1.bimap(
      _.integers.head,
      _.collect:
        case s"$op ${I(a)} ${I(b)} ${I(c)}" =>
          (Op.valueOf(op.capitalize), a, b, c),
    )

@main def debug(): Unit =
  var R0 = 1
  var R1 = 0
  var R2 = 0
  var R4 = 0

  R4 = 961

  if R0 == 1 then
    R4 = 10551361
    R0 = 0
  end if

  R1 = 1
  R2 = 1

  while R1 <= R4 do
    if R4 == R1 * R2 then R0 = R0 + R1
    R2 = R2 + 1
    if R2 > R4 then
      R1 = R1 + 1
      R2 = 1
    end if
  end while

  println(R0)
end debug

// #ip 3
// 0: addi 3 16 3     JMP 17
// 1: seti 1 2 1      R1 = 1
// 2: seti 1 1 2      R2 = 1
// 3: mulr 1 2 5      R5 = R1 * R2
// 4: eqrr 5 4 5      R5 = R4 == R5
// 5: addr 5 3 3      JMP R5 ? 7 : 6
// 6: addi 3 1 3      JMP 10
// 7: addr 1 0 0      R0 = R0 + R1
// 8: addi 2 1 2      R2 = R2 + 1
// 9: gtrr 2 4 5      R5 = R2 > R4
// 10: addr 3 5 3     JMP R5 ? 12 : 11
// 11: seti 2 3 3     JMP 3
// 12: addi 1 1 1     R1 = R1 + 1
// 13: gtrr 1 4 5     R5 = R1 > R4
// 14: addr 5 3 3     JMP R5 ? 16 : 15
// 15: seti 1 6 3     JMP 2
// 16: mulr 3 3 3     EXIT
// 17: addi 4 2 4     R4 = R4 + 2
// 18: mulr 4 4 4     R4 = R4 * R4
// 19: mulr 3 4 4     R4 = R4 * 19
// 20: muli 4 11 4    R4 = R4 * 11
// 21: addi 5 5 5     R5 = R5 + 5
// 22: mulr 5 3 5     R5 = R5 * 22
// 23: addi 5 15 5    R5 = R5 + 15
// 24: addr 4 5 4     R4 = R4 + R5
// 25: addr 3 0 3     JMP R0 ? 27 : 26
// 26: seti 0 6 3     JMP 1
// 27: setr 3 5 5     R5 = 27
// 28: mulr 5 3 5     R5 = R5 * 28
// 29: addr 3 5 5     R5 = R5 + 29
// 30: mulr 3 5 5     R5 = R5 * 30
// 31: muli 5 14 5    R5 = R5 * 14
// 32: mulr 5 3 5     R5 = R5 * 32
// 33: addr 4 5 4     R4 = R4 + R5  // R4 = R4 + 10550400
// 34: seti 0 5 0     R0 = 0
// 35: seti 0 1 3     JMP 1
