package org.merlin.aoc
package year2018

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

class Test extends AnyFreeSpec with Matchers:
  "2018" - {
    "day 01" - {
      "part 1" - {
        "sample" in (day01.part1(day01.sample) shouldBe 3)
        "actual" in (day01.part1(day01.actual) shouldBe 477)
      }
      "part 2" - {
        "sample" in (day01.part2(day01.sample) shouldBe 2)
        "actual" in (day01.part2(day01.actual) shouldBe 390)
      }
    }
    "day 02" - {
      "part 1" - {
        "sample" in (day02.part1(day02.sample1) shouldBe 12)
        "actual" in (day02.part1(day02.actual) shouldBe 5478)
      }
      "part 2" - {
        "sample" in (day02.part2(day02.sample2) shouldBe "fgij")
        "actual" in (day02.part2(day02.actual) shouldBe "qyzphxoiseldjrntfygvdmanu")
      }
    }
    "day 03" - {
      "part 1" - {
        "sample" in (day03.part1(day03.sample) shouldBe 4)
        "actual" in (day03.part1(day03.actual) shouldBe 111935)
      }
      "part 2" - {
        "sample" in (day03.part2(day03.sample) shouldBe 3)
        "actual" in (day03.part2(day03.actual) shouldBe 650)
      }
    }
    "day 04" - {
      "part 1" - {
        "sample" in (day04.part1(day04.sample) shouldBe 240)
        "actual" in (day04.part1(day04.actual) shouldBe 39422)
      }
      "part 2" - {
        "sample" in (day04.part2(day04.sample) shouldBe 4455)
        "actual" in (day04.part2(day04.actual) shouldBe 65474)
      }
    }
    "day 05" - {
      "part 1" - {
        "sample" in (day05.part1(day05.sample) shouldBe 10)
        "actual" in (day05.part1(day05.actual) shouldBe 10450)
      }
      "part 2" - {
        "sample" in (day05.part2(day05.sample) shouldBe 4)
        "actual" in (day05.part2(day05.actual) shouldBe 4624)
      }
    }
    "day 06" - {
      "part 1" - {
        "sample" in (day06.part1(day06.sample) shouldBe 17)
        "actual" in (day06.part1(day06.actual) shouldBe 6047)
      }
      "part 2" - {
        "sample" in (day06.part2(day06.sample) shouldBe 16)
        "actual" in (day06.part2(day06.actual) shouldBe 46320)
      }
    }
  }
end Test
