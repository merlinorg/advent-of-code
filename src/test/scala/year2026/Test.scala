package org.merlin.aoc
package year2026

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

class Test extends AnyFreeSpec with Matchers:
  "2026" - {
    "day 01" - {
      "part 1" - {
        "sample" in (day01.part1(day01.sample) shouldBe 186276)
        "actual" in (day01.part1(day01.actual) shouldBe 43117448)
      }
      "part 2" - {
        "sample" in (day01.part2(day01.sample) shouldBe 193050)
        "actual" in (day01.part2(day01.actual) shouldBe 9623400)
      }
    }
  }
end Test
