package dev.nheggoe.aoc26

import dev.nheggoe.aoc.Input
import dev.nheggoe.aoc26.Day07.*
import munit.FunSuite

class Day07Test extends FunSuite {
  given Input = """A is at 10606,13707
                  |B is +17,-161 from A
                  |C is -91,+60 from D
                  |E is at 10379,13888
                  |G is +0,-0 from H
                  |SHOVEL is between F and C
                  |F is at 9960,13817
                  |D is between E and B""".stripMargin

  test("coordinate operation") {
    val x = Coordinate(123, 456)
    val y = x.offset(-2, +8)
    assertEquals(y, Coordinate(121, 464))

    val z = x <|> y
    assertEquals(z, Coordinate(122, 460))
  }

  test("partOne") {
    assertEquals(partOne, Coordinate(10185, 13797))
  }
}
