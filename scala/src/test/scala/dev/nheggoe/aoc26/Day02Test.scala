package dev.nheggoe.aoc26

import dev.nheggoe.aoc.Input
import munit.FunSuite

class Day02Test extends FunSuite {

  test("partOne") {
    assertEquals(Day02.partOne(using "obbvb"), 16)
    assertEquals(Day02.partOne(using "roygbv"), 11)
    assertEquals(Day02.partOne(using "vbgyor"), 30)
    assertEquals(Day02.partOne(using "vvvvvv"), 35)
  }

}
