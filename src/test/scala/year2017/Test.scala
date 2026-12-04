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
    "day 11" - {
      "part 1" - {
        "sample" in (day11.part1(day11.sample) shouldBe 3)
        "actual" in (day11.part1(day11.actual) shouldBe 805)
      }
      "part 2" - {
        "sample" in (day11.part2(day11.sample) shouldBe 3)
        "actual" in (day11.part2(day11.actual) shouldBe 1535)
      }
    }
    "day 12" - {
      "part 1" - {
        "sample" in (day12.part1(day12.sample) shouldBe 6)
        "actual" in (day12.part1(day12.actual) shouldBe 152)
      }
      "part 2" - {
        "sample" in (day12.part2(day12.sample) shouldBe 2)
        "actual" in (day12.part2(day12.actual) shouldBe 186)
      }
    }
    "day 13" - {
      "part 1" - {
        "sample" in (day13.part1(day13.sample) shouldBe 24)
        "actual" in (day13.part1(day13.actual) shouldBe 2604)
      }
      "part 2" - {
        "sample" in (day13.part2(day13.sample) shouldBe 10)
        "actual" in (day13.part2(day13.actual) shouldBe 3941460)
      }
    }
    "day 14" - {
      "part 1" - {
        "sample" in (day14.part1(day14.sample) shouldBe 8108)
        "actual" in (day14.part1(day14.actual) shouldBe 8214)
      }
      "part 2" - {
        "sample" in (day14.part2(day14.sample) shouldBe 1242)
        "actual" in (day14.part2(day14.actual) shouldBe 1093)
      }
    }
    "day 15" - {
      "part 1" - {
        "sample" in (day15.part1(day15.sample) shouldBe 588)
        "actual" in (day15.part1(day15.actual) shouldBe 573)
      }
      "part 2" - {
        "sample" in (day15.part2(day15.sample) shouldBe 309)
        "actual" in (day15.part2(day15.actual) shouldBe 294)
      }
    }
    "day 16" - {
      "part 1" - {
        "sample" in (day16.part1(day16.sample) shouldBe "baedc")
        "actual" in (day16.part1(day16.actual) shouldBe "kbednhopmfcjilag")
      }
      "part 2" - {
        "sample" in (day16.part2(day16.sample) shouldBe "abcde")
        "actual" in (day16.part2(day16.actual) shouldBe "fbmcgdnjakpioelh")
      }
    }
    "day 17" - {
      "part 1" - {
        "sample" in (day17.part1(day17.sample) shouldBe 638)
        "actual" in (day17.part1(day17.actual) shouldBe 1244)
      }
      "part 2" - {
        "sample" in (day17.part2(day17.sample) shouldBe 1222153)
        "actual" in (day17.part2(day17.actual) shouldBe 11162912)
      }
    }
    "day 18" - {
      "part 1" - {
        "sample" in (day18.part1(day18.sample1) shouldBe 4)
        "actual" in (day18.part1(day18.actual) shouldBe 2951)
      }
      "part 2" - {
        "sample" in (day18.part2(day18.sample2) shouldBe 3)
        "actual" in (day18.part2(day18.actual) shouldBe 7366)
      }
    }
    "day 19" - {
      "part 1" - {
        "sample" in (day19.part1(day19.sample) shouldBe "ABCDEF")
        "actual" in (day19.part1(day19.actual) shouldBe "VTWBPYAQFU")
      }
      "part 2" - {
        "sample" in (day19.part2(day19.sample) shouldBe 38)
        "actual" in (day19.part2(day19.actual) shouldBe 17358)
      }
    }
    "day 20" - {
      "part 1" - {
        "sample" in (day20.part1(day20.sample1) shouldBe 0)
        "actual" in (day20.part1(day20.actual) shouldBe 91)
      }
      "part 2" - {
        "sample" in (day20.part2(day20.sample2) shouldBe 4)
        "actual" in (day20.part2(day20.actual) shouldBe 567)
      }
    }
    "day 21" - {
      "part 1" - {
        "sample" in (day21.part1(day21.sample) shouldBe 12)
        "actual" in (day21.part1(day21.actual) shouldBe 110)
      }
      "part 2" - {
        "sample" in (day21.part2(day21.sample) shouldBe 12)
        "actual" in (day21.part2(day21.actual) shouldBe 1277716)
      }
    }
    "day 22" - {
      "part 1" - {
        "sample" in (day22.part1(day22.sample) shouldBe 5587)
        "actual" in (day22.part1(day22.actual) shouldBe 5176)
      }
      "part 2" - {
        "sample" in (day22.part2(day22.sample) shouldBe 2511944)
        "actual" in (day22.part2(day22.actual) shouldBe 2512017)
      }
    }
    "day 23" - {
      "part 1" - {
        "actual" in (day23.part1(day23.actual) shouldBe 5929)
      }
      "part 2" - {
        "actual" in (day23.part2(day23.actual) shouldBe 907)
      }
    }
    "day 24" - {
      "part 1" - {
        "sample" in (day24.part1(day24.sample) shouldBe 31)
        "actual" in (day24.part1(day24.actual) shouldBe 1695)
      }
      "part 2" - {
        "sample" in (day24.part2(day24.sample) shouldBe 19)
        "actual" in (day24.part2(day24.actual) shouldBe 1673)
      }
      "part 2 alt" - {
        "sample" in (day24.part2Alt(day24.sample) shouldBe 19)
        "actual" in (day24.part2Alt(day24.actual) shouldBe 1673)
      }
    }
    "day 25" - {
      "part 1" - {
        "sample" in (day25.part1(day25.sample) shouldBe 3)
        "actual" in (day25.part1(day25.actual) shouldBe 4387)
      }
    }
  }
end Test
