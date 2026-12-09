package dev.nheggoe.aoc26

import dev.nheggoe.aoc26.Day03.*
import munit.FunSuite

class Day03Test extends FunSuite {

  val testData = Map(
    1 -> Seq(
      """#...#
        |.....
        |.....
        |.....
        |#...#""".stripMargin,
      """.#..#
        |.....
        |.....
        |.#..#
        |.....""".stripMargin,
      """.....
        |.....
        |.##..
        |.##..
        |.....""".stripMargin,
      """#.###
        |.##.#
        |##.##
        |.#.#.
        |.##.#""".stripMargin,
    ),
    2 -> Seq(
      """#..#
        |.##.
        |.##.
        |#..#""".stripMargin,
      """#...#
        |.....
        |..#.#
        |.....
        |#.#.#""".stripMargin,
      """#...#..
        |.......
        |..#...#
        |.......
        |#...#..
        |.......
        |..#...#""".stripMargin,
      """.##..
        |.##.#
        |.....
        |#.##.
        |..##.""".stripMargin,
    ),
    5 -> Seq(
      """#.#.#
        |.....
        |#.#.#
        |.....
        |#.#.#""".stripMargin,
    ),
    30 -> Seq(
      """#####
        |#####
        |#####
        |#####
        |#####""".stripMargin,
    )
  )

  test("partOne") {
    for {
      (expected, inputs) <- testData
      input <- inputs
    } do assertEquals(partOne(using input), expected)
  }

}
