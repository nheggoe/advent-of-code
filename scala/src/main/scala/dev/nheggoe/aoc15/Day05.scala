package dev.nheggoe.aoc15

import dev.nheggoe.aoc.{AocDay, Input}

object Day05 extends AocDay[Int](5) {

  def partOne(using Input): Answer = {
    input.linesIterator.count(isNiceStringPartOne)
  }

  def partTwo(using Input): Answer = {
    input.linesIterator.count(isNiceStringPartTwo)
  }

  def isNiceStringPartOne(input: String): Boolean = {
    val vowels = "aeiou".toSet
    val naughty = Set("ab", "cd", "pq", "xy")

    input.count(vowels.contains) >= 3
    && input.sliding(2).exists(s => s(0) == s(1))
    && !input.sliding(2).exists(naughty.contains)
  }

  def isNiceStringPartTwo(input: String): Boolean = {
    def containsOneLetterBetween = input.sliding(3).exists(s => s(0) == s(2))
    def containsDoublePair = input.sliding(2).zipWithIndex.exists { (pair, i) =>
      input.indexOf(pair, i + 2) >= 0
    }
    containsOneLetterBetween && containsDoublePair
  }

}
