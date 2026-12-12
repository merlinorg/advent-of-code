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
    "day 02" - {
      "part 1" - {
        "sample" in (day02.part1(day02.sample1) shouldBe 16)
        "actual" in (day02.part1(day02.actual) shouldBe 3756)
      }
      "part 2" - {
        "sample" in (day02.part2(day02.sample2) shouldBe 33)
        "actual" in (day02.part2(day02.actual) shouldBe 6247)
      }
    }
    "day 03" - {
      "part 1" - {
        "sample" in (day03.part1(day03.sample1) shouldBe 30)
        "actual" in (day03.part1(day03.actual) shouldBe 411)
      }
      "part 2" - {
        "sample" in (day03.part2(day03.sample2) shouldBe 196)
        "actual" in (day03.part2(day03.actual) shouldBe 2730)
      }
    }
    "day 04" - {
      "part 1" - {
        "sample" in (day04.part1(day04.sample) shouldBe 16)
        "actual" in (day04.part1(day04.actual) shouldBe 8005)
      }
      "part 2" - {
        "sample" in (day04.part2(day04.sample) shouldBe 29)
        "actual" in (day04.part2(day04.actual) shouldBe 1965)
      }
      "part 2 alt" - {
        "sample" in (day04.part2Alt(day04.sample) shouldBe 29)
        "actual" in (day04.part2Alt(day04.actual) shouldBe 1965)
      }
    }
    "day 05" - {
      "part 1" - {
        "sample" in (day05.part1(day05.sample) shouldBe 4268)
        "actual" in (day05.part1(day05.actual) shouldBe 18827)
      }
      "part 2" - {
        "sample" in (day05.part2(day05.sample) shouldBe 35332647)
        "actual" in (day05.part2(day05.actual) shouldBe 40752998)
      }
      "part 2 alt" - {
        "sample" in (day05.part2Alt(day05.sample) shouldBe 35332647)
        "actual" in (day05.part2Alt(day05.actual) shouldBe 40752998)
      }
    }
    "day 06" - {
      "part 1" - {
        "sample" in (day06.part1(day06.sample) shouldBe 6)
        "actual" in (day06.part1(day06.actual) shouldBe 922)
      }
      "part 2" - {
        "sample" in (day06.part2(day06.sample) shouldBe (12, 22))
        "actual" in (day06.part2(day06.actual) shouldBe (33, 42))
      }
    }
    "day 07" - {
      "part 1" - {
        "sample" in (day07.part1(day07.sample) shouldBe (10185, 13797))
        "actual" in (day07.part1(day07.actual) shouldBe (14381, 17240))
      }
      "part 2" - {
        "actual" in (day07.part2(day07.actual) shouldBe (13215, 14202))
      }
    }
    "day 07 lib" - {
      "part 1" - {
        "sample" in (day07lib.part1(day07lib.sample) shouldBe (10185, 13797))
        "actual" in (day07lib.part1(day07lib.actual) shouldBe (14381, 17240))
      }
      "part 2" - {
        "actual" in (day07lib.part2(day07lib.actual) shouldBe (13215, 14202))
      }
    }
    "day 07 mp" - {
      "part 1" - {
        "sample" in (day07mp.part1(day07mp.sample) shouldBe (10185, 13797))
        "actual" in (day07mp.part1(day07mp.actual) shouldBe (14381, 17240))
      }
      "part 2" - {
        "actual" in (day07mp.part2(day07mp.actual) shouldBe (13215, 14202))
      }
    }
    "day 08" - {
      "part 1" - {
        "sample" in (day08.part1(day08.sample) shouldBe "dceacbed")
        "actual" in (day08.part1(day08.actual) shouldBe "pwdqrbdgkpbqrgkp")
      }
      "part 2" - {
        "sample" in (day08.part2(day08.sample) shouldBe "edebcaac")
        "actual" in (day08.part2(day08.actual) shouldBe "pwrgkbpwdqrggdbp")
      }
    }
    "day 09" - {
      "part 1" - {
        "sample" in (day09.part1(day09.sample) shouldBe 1853455)
        "actual" in (day09.part1(day09.actual) shouldBe 8027335701L)
      }
      "part 2" - {
        "sample" in (day09.part2(day09.sample) shouldBe 2663193)
        "actual" in (day09.part2(day09.actual) shouldBe 8736555205L)
      }
    }
    "day 10" - {
      "part 1" - {
        "sample" in (day10.part1(day10.sample) shouldBe 48384)
        "actual" in (day10.part1(day10.actual) shouldBe 35880192000L)
      }
      "part 2" - {
        "sample" in (day10.part2(day10.sample) shouldBe 11424)
        "actual" in (day10.part2(day10.actual) shouldBe 866455425L)
      }
    }
    "day 11" - {
      "part 1" - {
        "sample" in (day11.part1(day11.sample) shouldBe 3545)
        "actual" in (day11.part1(day11.actual) shouldBe 35083925)
      }
      "part 2" - {
        "sample" in (day11.part2(day11.sample) shouldBe 40)
        "actual" in (day11.part2(day11.actual) shouldBe 133742684096692L)
      }
    }
    "day 12" - {
      "part 1" - {
        "sample" in (day12.part1(day12.sample) shouldBe 19472200)
        "actual" in (day12.part1(day12.actual) shouldBe 907931040455146L)
      }
    }
  }
end Test
