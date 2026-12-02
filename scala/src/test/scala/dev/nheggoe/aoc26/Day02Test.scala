package dev.nheggoe.aoc26

import dev.nheggoe.aoc.Input
import dev.nheggoe.aoc26.Day02.*
import munit.FunSuite

class Day02Test extends FunSuite {

  test("partOne") {
    assertEquals(partOne(using "obbvb"), 16)
    assertEquals(partOne(using "roygbv"), 11)
    assertEquals(partOne(using "vbgyor"), 30)
    assertEquals(partOne(using "vvvvvv"), 35)
  }

  test("partTwo") {
    assertEquals(partTwo(using "rybryb"), 32)
    assertEquals(partTwo(using "vrvbvg"), 33)
    assertEquals(partTwo(using "groovyyoyo"), 55)
    assertEquals(partTwo(using "roygbvroygbvroygbv"), 103)
  }

}
