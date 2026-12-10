package dev.nheggoe.aoc26

import dev.nheggoe.aoc.Input
import dev.nheggoe.aoc26.Day04.*
import munit.FunSuite

class Day04Test extends FunSuite {
  given Input = """rgbrgbrgbr
                  |?rv
                  |o??v???y
                  |??bg?v??
                  |??b?????
                  |???""".stripMargin

  test("variants") {
    given Conversion[String, List[Char]] = _.toList
    assertEquals("?ab".variants, colors.map(_ :: 'a' :: 'b' :: Nil))
    assertEquals("a?b".variants, colors.map('a' :: _ :: 'b' :: Nil))
    assertEquals("ab?".variants, colors.map('a' :: 'b' :: _ :: Nil))
  }

  List(
    "rgbrgbrgbr" -> 3,
    "?rv" -> 2,
    "o??v???y" -> 5,
  ).foreach { (input, expected) =>
    test(s"partOne: $input") {
      assertEquals(partOne(using input), expected)
    }
  }

  test("partOne") {
    assertEquals(partOne, 16)
  }

  test("partTwo") {
    assertEquals(
      partTwo(using "rro???g?g?????r???????g???yy?v?o???vb?g???y??v?or????r?o????????r??v?r"),
      16
    )
  }
}
