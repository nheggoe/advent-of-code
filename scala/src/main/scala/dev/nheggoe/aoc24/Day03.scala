package dev.nheggoe.aoc24

import dev.nheggoe.aoc.{AocDay, Input}

import scala.util.matching.Regex

/** @see `https://adventofcode.com/2024/day/3` */
object Day03 extends AocDay[Long](3) {
  private val mulPattern: Regex = """mul\((\d+),(\d+)\)""".r
  private val allPattern: Regex =
    """(mul\((\d+),(\d+)\)|do\(\)|don't\(\))""".r

  def partOne(using Input): Answer =
    mulPattern
      .findAllIn(input)
      .map { case mulPattern(a, b) =>
        a.nn.toLong * b.nn.toLong
      }
      .sum

  def partTwo(using Input): Answer = {
    val (_, res2) = allPattern
      .findAllIn(input)
      .foldLeft((true, 0: Long)) {
        case ((true, sum), mulPattern(a, b)) =>
          (true, sum + a.nn.toLong * b.nn.toLong)
        case ((_, sum), "don't()") => (false, sum)
        case ((_, sum), "do()")    => (true, sum)
        case ((flag, sum), _)      => (flag, sum)
      }
    res2
  }
}
