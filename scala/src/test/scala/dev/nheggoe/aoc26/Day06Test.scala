package dev.nheggoe.aoc26

import dev.nheggoe.aoc.Input
import dev.nheggoe.aoc26.Day06.*
import munit.FunSuite

class Day06Test extends FunSuite {
  given Input = """7-8
                  |6-9,8
                  |1-4,6
                  |5-7,6,2
                  |9-2,4
                  |3-1
                  |8-3""".stripMargin

  test("parse Nodes") {
    val ns = "1-4,6" match {
      case s"${Nodes(ns)}" => ns
      case _               => unreachable
    }
    assertEquals(
      ns,
      Map(
        1 -> Set(4, 6),
        4 -> Set(1),
        6 -> Set(1),
      )
    )
  }

  test("parsing") {

    assertEquals(
      nodes,
      Map(
        1 -> Set(3, 4, 6),
        2 -> Set(5, 9),
        3 -> Set(1, 8),
        4 -> Set(1, 9),
        5 -> Set(2, 6, 7),
        6 -> Set(1, 5, 8, 9),
        7 -> Set(5, 8),
        8 -> Set(3, 6, 7),
        9 -> Set(2, 4, 6),
      )
    )
  }

  test("partOne") {
    assertEquals(partOne, 6)
  }

}
