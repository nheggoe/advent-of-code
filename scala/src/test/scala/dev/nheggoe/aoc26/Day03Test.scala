package dev.nheggoe.aoc26

import dev.nheggoe.aoc.Input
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

  List(
    List(
      """#...#
        |.....
        |.....
        |.....
        |#...#""".stripMargin,
      """.#...
        |....#
        |.....
        |#....
        |...#.""".stripMargin,
      """..#..
        |.....
        |#...#
        |.....
        |..#..""".stripMargin,
      """....#..
        |.......
        |#......
        |.......
        |......#
        |.......
        |..#....""".stripMargin,
    ) -> 1,
    List(
      """#..#..#
        |.......
        |.......
        |#..#..#
        |.......
        |.......
        |#..#..#""".stripMargin,
      """..#....
        |....#..
        |.#....#
        |...#...
        |#....#.
        |..#....
        |....#..""".stripMargin
    ) -> 6,
    List(
      """#.###
        |.##.#
        |##.##
        |.#.#.
        |.##.#""".stripMargin
    ) -> 5,
    List(
      """#######
        |#######
        |#######
        |#######
        |#######
        |#######
        |#######""".stripMargin,
    ) -> 196,
  ).foreach { (list, expected) =>
    list.foreach { input =>
      test(s"partTwo: $input") {
        assertEquals(partTwo(using input), expected)
      }
    }
  }

}
