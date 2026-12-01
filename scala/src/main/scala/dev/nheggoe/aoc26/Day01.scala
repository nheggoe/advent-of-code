package dev.nheggoe.aoc26

import dev.nheggoe.aoc.{AocDay, Input}

object Day01 extends AocDay(1) {

  def productOfThreeByFrequency(using Ordering[Int])(using Input): Int = {
    val counts = lines.groupMapReduce(_.toInt)(_ => 1)(_ + _)
    val ranked = counts.toSeq.sortBy(_._2)
    ranked.take(3).map(_._1).product
  }

  def partOne(using Input): Int =
    productOfThreeByFrequency(using Ordering.Int.reverse)

  def partTwo(using Input): Int =
    productOfThreeByFrequency
}
