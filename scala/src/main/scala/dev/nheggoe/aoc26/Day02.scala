package dev.nheggoe.aoc26

import dev.nheggoe.aoc.{AocDay, Input}

object Day02 extends AocDay(2) {

  lazy val pattern: LazyList[Char] =
    LazyList('r', 'o', 'y', 'g', 'b', 'v') #::: pattern

  def partOne(using Input): Any = {
    input.toSeq
      .foldLeft((0, pattern)) { case ((counter, list), instruction) =>
        val (prefix, rest) = list.tail.span(_ != instruction)
        (counter + prefix.length + 1, rest)
      }
      ._1
  }

  def partTwo(using Input): Any = ???
}
