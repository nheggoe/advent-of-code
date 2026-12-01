package dev.nheggoe.aoc26

import dev.nheggoe.aoc.Input
import munit.FunSuite

class Day01Test extends FunSuite {
  given Input = """57
                  |57
                  |55
                  |57
                  |76
                  |78
                  |57
                  |45
                  |43
                  |78
                  |43
                  |76
                  |43
                  |78
                  |57
                  |45
                  |57
                  |76
                  |43
                  |43
                  |76""".stripMargin

  test("partOne") {
    assertEquals(Day01.partOne, 186276)
  }

  test("partTwo") {
    assertEquals(Day01.partTwo, 193050)
  }
}
