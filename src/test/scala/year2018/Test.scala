package org.merlin.aoc
package year2018

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers
import org.scalatest.tagobjects.Slow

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
    "day 07" - {
      "part 1" - {
        "sample" in (day07.part1(day07.sample) shouldBe "CABDFE")
        "actual" in (day07.part1(day07.actual) shouldBe "IJLFUVDACEHGRZPNKQWSBTMXOY")
      }
      "part 2" - {
        "sample" in (day07.part2(day07.sample) shouldBe 15)
        "actual" in (day07.part2(day07.actual) shouldBe 1072)
      }
    }
    "day 08" - {
      "part 1" - {
        "sample" in (day08.part1(day08.sample) shouldBe 138)
        "actual" in (day08.part1(day08.actual) shouldBe 46962)
      }
      "part 2" - {
        "sample" in (day08.part2(day08.sample) shouldBe 66)
        "actual" in (day08.part2(day08.actual) shouldBe 22633)
      }
    }
    "day 09" - {
      "part 1" - {
        "sample" in (day09.part1(day09.sample) shouldBe 32)
        "actual" in (day09.part1(day09.actual) shouldBe 410375)
      }
      "part 2" - {
        "sample" in (day09.part2(day09.sample) shouldBe 22563)
        "actual" in (day09.part2(day09.actual) shouldBe 3314195047L)
      }
    }
    "day 10" - {
      "part 1" - {
        "sample" in (day10.part1(day10.sample) shouldBe
          """#...#..###
            |#...#...#.
            |#...#...#.
            |#####...#.
            |#...#...#.
            |#...#...#.
            |#...#...#.
            |#...#..###""".stripMargin)
        "actual" in (day10.part1(day10.actual) shouldBe
          """.####...######..#....#..#....#...####....####....####...#....#
            |#....#..#.......##...#..#...#...#....#..#....#..#....#..#....#
            |#.......#.......##...#..#..#....#.......#.......#.......#....#
            |#.......#.......#.#..#..#.#.....#.......#.......#.......#....#
            |#.......#####...#.#..#..##......#.......#.......#.......######
            |#..###..#.......#..#.#..##......#.......#..###..#..###..#....#
            |#....#..#.......#..#.#..#.#.....#.......#....#..#....#..#....#
            |#....#..#.......#...##..#..#....#.......#....#..#....#..#....#
            |#...##..#.......#...##..#...#...#....#..#...##..#...##..#....#
            |.###.#..#.......#....#..#....#...####....###.#...###.#..#....#""".stripMargin)
      }
      "part 2" - {
        "sample" in (day10.part2(day10.sample) shouldBe 3)
        "actual" in (day10.part2(day10.actual) shouldBe 10274)
      }
    }
    "day 11" - {
      "part 1" - {
        "sample" in (day11.part1(day11.sample) shouldBe "33,45")
        "actual" in (day11.part1(day11.actual) shouldBe "21,13")
      }
      "part 2" - {
        "sample" in (day11.part2(day11.sample) shouldBe "90,269,16")
        "actual" in (day11.part2(day11.actual) shouldBe "235,268,13")
      }
    }
    "day 12" - {
      "part 1" - {
        "sample" in (day12.part1(day12.sample) shouldBe 325)
        "actual" in (day12.part1(day12.actual) shouldBe 3120)
      }
      "part 2" - {
        "sample" in (day12.part2(day12.sample) shouldBe 999999999374L)
        "actual" in (day12.part2(day12.actual) shouldBe 2950000001598L)
      }
    }
    "day 13" - {
      "part 1" - {
        "sample" in (day13.part1(day13.sample1) shouldBe "7,3")
        "actual" in (day13.part1(day13.actual) shouldBe "41,22")
      }
      "part 2" - {
        "sample" in (day13.part2(day13.sample2) shouldBe "6,4")
        "actual" in (day13.part2(day13.actual) shouldBe "84,90")
      }
    }
    "day 14" - {
      "part 1" - {
        "sample" in (day14.part1(day14.sample1) shouldBe 5158916779L)
        "actual" in (day14.part1(day14.actual) shouldBe 1221283494L)
      }
      "part 2" - {
        "sample" in (day14.part2(day14.sample2) shouldBe 9)
        "actual" in (day14.part2(day14.actual) shouldBe 20261485)
      }
    }
    "day 15" - {
      "part 1" - {
        "sample" in (day15.part1(day15.sample) shouldBe 27730)
        "actual" in (day15.part1(day15.actual) shouldBe 243390)
      }
      "part 2" - {
        "sample" in (day15.part2(day15.sample) shouldBe 4988)
        "actual" in (day15.part2(day15.actual) shouldBe 59886)
      }
    }
    "day 16" - {
      "part 1" - {
        "sample" in (day16.part1(day16.sample) shouldBe 1)
        "actual" in (day16.part1(day16.actual) shouldBe 500)
      }
      "part 2" - {
        "actual" in (day16.part2(day16.actual) shouldBe 533)
      }
    }
    "day 17" - {
      "part 1" - {
        "sample" in (day17.part1(day17.sample) shouldBe 57)
        "actual" in (day17.part1(day17.actual) shouldBe 34775)
      }
      "part 2" - {
        "sample" in (day17.part2(day17.sample) shouldBe 29)
        "actual" in (day17.part2(day17.actual) shouldBe 27086)
      }
    }
    "day 18" - {
      "part 1" - {
        "sample" in (day18.part1(day18.sample) shouldBe 1147)
        "actual" in (day18.part1(day18.actual) shouldBe 539682)
      }
      "part 2" - {
        "sample" in (day18.part2(day18.sample) shouldBe 0)
        "actual" in (day18.part2(day18.actual) shouldBe 226450)
      }
    }
    "day 19" - {
      "part 1" - {
        "sample" in (day19.part1(day19.sample) shouldBe 7)
        "actual" in (day19.part1(day19.actual) shouldBe 993)
      }
      "part 2" - {
        "actual" in (day19.part2(day19.actual) shouldBe 10708912)
      }
    }
    "day 20" - {
      "part 1" - {
        "sample" in (day20.part1(day20.sample) shouldBe 31)
        "actual" in (day20.part1(day20.actual) shouldBe 3207)
      }
      "part 2" - {
        "actual" in (day20.part2(day20.actual) shouldBe 8361)
      }
    }
    "day 21" - {
      "part 1" - {
        "actual" in (day21.part1(day21.actual) shouldBe 7129803)
      }
      "part 2" - {
        "actual" taggedAs Slow in (day21.part2(day21.actual) shouldBe 12284643)
      }
    }
    "day 22" - {
      "part 1" - {
        "sample" in (day22.part1(day22.sample) shouldBe 114)
        "actual" in (day22.part1(day22.actual) shouldBe 10204)
      }
      "part 2" - {
        "sample" in (day22.part2(day22.sample) shouldBe 45)
        "actual" in (day22.part2(day22.actual) shouldBe 1004)
      }
    }
    "day 23" - {
      "part 1" - {
        "sample" in (day23.part1(day23.sample1) shouldBe 7)
        "actual" in (day23.part1(day23.actual) shouldBe 248)
      }
      "part 2" - {
        "sample" in (day23.part2(day23.sample2) shouldBe 36)
        "actual" in (day23.part2(day23.actual) shouldBe 124623002)
      }
    }
    "day 24" - {
      "part 1" - {
        "sample" in (day24.part1(day24.sample) shouldBe 5216)
        "actual" in (day24.part1(day24.actual) shouldBe 26914)
      }
      "part 2" - {
        "sample" in (day24.part2(day24.sample) shouldBe 51)
        "actual" in (day24.part2(day24.actual) shouldBe 862)
      }
    }
    "day 25" - {
      "part 1" - {
        "sample" in (day25.part1(day25.sample) shouldBe 2)
        "actual" in (day25.part1(day25.actual) shouldBe 422)
      }
    }
  }
end Test
