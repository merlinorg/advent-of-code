package org.merlin.aoc
package year2017

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

class Test extends AnyFreeSpec with Matchers:
  "2017" - {
    "day 01" - {
      "part 1" - {
        "sample" in (day01.part1(day01.sample) shouldBe 3)
        "actual" in (day01.part1(day01.actual) shouldBe 1175)
      }
      "part 2" - {
        "sample" in (day01.part2(day01.sample) shouldBe 0)
        "actual" in (day01.part2(day01.actual) shouldBe 1166)
      }
    }
    "day 02" - {
      "part 1" - {
        "sample" in (day02.part1(day02.sample1) shouldBe 18)
        "actual" in (day02.part1(day02.actual) shouldBe 45972)
      }
      "part 2" - {
        "sample" in (day02.part2(day02.sample2) shouldBe 9)
        "actual" in (day02.part2(day02.actual) shouldBe 326)
      }
    }
    "day 03" - {
      "part 1" - {
        "sample" in (day03.part1(day03.sample) shouldBe 31)
        "actual" in (day03.part1(day03.actual) shouldBe 475)
      }
      "part 2" - {
        "sample" in (day03.part2(day03.sample) shouldBe 1968)
        "actual" in (day03.part2(day03.actual) shouldBe 279138)
      }
    }
    "day 04" - {
      "part 1" - {
        "sample" in (day04.part1(day04.sample1) shouldBe 2)
        "actual" in (day04.part1(day04.actual) shouldBe 383)
      }
      "part 2" - {
        "sample" in (day04.part2(day04.sample2) shouldBe 3)
        "actual" in (day04.part2(day04.actual) shouldBe 265)
      }
    }
    "day 05" - {
      "part 1" - {
        "sample" in (day05.part1(day05.sample) shouldBe 5)
        "actual" in (day05.part1(day05.actual) shouldBe 342669)
      }
      "part 2" - {
        "sample" in (day05.part2(day05.sample) shouldBe 10)
        "actual" in (day05.part2(day05.actual) shouldBe 25136209)
      }
    }
    "day 06" - {
      "part 1" - {
        "sample" in (day06.part1(day06.sample) shouldBe 5)
        "actual" in (day06.part1(day06.actual) shouldBe 12841)
      }
      "part 2" - {
        "sample" in (day06.part2(day06.sample) shouldBe 4)
        "actual" in (day06.part2(day06.actual) shouldBe 8038)
      }
    }
    "day 07" - {
      "part 1" - {
        "sample" in (day07.part1(day07.sample) shouldBe "tknk")
        "actual" in (day07.part1(day07.actual) shouldBe "vgzejbd")
      }
      "part 2" - {
        "sample" in (day07.part2(day07.sample) shouldBe 60)
        "actual" in (day07.part2(day07.actual) shouldBe 1226)
      }
    }
    "day 08" - {
      "part 1" - {
        "sample" in (day08.part1(day08.sample) shouldBe 1)
        "actual" in (day08.part1(day08.actual) shouldBe 6343)
      }
      "part 2" - {
        "sample" in (day08.part2(day08.sample) shouldBe 10)
        "actual" in (day08.part2(day08.actual) shouldBe 7184)
      }
    }
    "day 09" - {
      "part 1" - {
        "sample" in (day09.part1(day09.sample) shouldBe 3)
        "actual" in (day09.part1(day09.actual) shouldBe 12505)
      }
      "part 2" - {
        "sample" in (day09.part2(day09.sample) shouldBe 17)
        "actual" in (day09.part2(day09.actual) shouldBe 6671)
      }
    }
    "day 10" - {
      "part 1" - {
        "sample" in (day10.part1(day10.sample1) shouldBe 12)
        "actual" in (day10.part1(day10.actual) shouldBe 11375)
      }
      "part 2" - {
        "sample" in (day10.part2(day10.sample2) shouldBe "33efeb34ea91902bb2f59c9920caa6cd")
        "actual" in (day10.part2(day10.actual) shouldBe "e0387e2ad112b7c2ef344e44885fe4d8")
      }
    }
  }
end Test
