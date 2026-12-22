package dev.nheggoe.aoc26

import dev.nheggoe.aoc.Input
import dev.nheggoe.aoc26.Day05.Button.*
import dev.nheggoe.aoc26.Day05.{Button, *}
import munit.FunSuite

class Day05Test extends FunSuite {
  given Input = """[9] [*9] [/2] [1->9] [oct] [bksp]"""

  test("parse buttons") {
    val buttons = summon[Input].value match {
      case Buttons(bs) => bs
      case _           => Nil
    }
    assertEquals(
      buttons,
      Number(9) ::
        Multiply(9) ::
        Divide(2) ::
        Mapping(1, 9) ::
        Octal ::
        Backspace ::
        Nil
    )
  }

  List(
    btn"" -> 0,
    btn"[9][oct][bksp]" -> 1,
    btn"[9][/2][/2]" -> 2,
    btn"[9][/2]" -> 4,
    btn"[9][oct][/2]" -> 5,
    btn"[9][*9][bksp]" -> 8,
    btn"[9]" -> 9,
    btn"[9][oct]" -> 11,
    btn"[9][oct][oct]" -> 13,
    btn"[9][/2][*9]" -> 36,
    btn"[9][*9][/2]" -> 40,
    btn"[9][9][/2]" -> 49,
    btn"[9][*9]" -> 81,
    btn"[9][*9][1->9]" -> 89,
    btn"[9][9]" -> 99,
    btn"[9][oct][9]" -> 119,
    btn"[9][*9][oct]" -> 121,
    btn"[9][9][oct]" -> 143,
    btn"[9][*9][*9]" -> 729,
    btn"[9][*9][9]" -> 819,
    btn"[9][9][*9]" -> 891,
    btn"[9][9][9]" -> 999,
  ).foreach { (buttons, expected) =>
    test(s"eval: $expected") {
      assertEquals(eval(buttons), expected)
    }
  }

  test("partOne") {
    assertEquals(partOne, 4268)
  }

  test("partTwo") {
    assertEquals(partTwo, 35332647)
  }
}
