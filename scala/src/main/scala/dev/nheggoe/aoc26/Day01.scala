package dev.nheggoe.aoc26

import dev.nheggoe.aoc.{AocDay, Input}
import dev.nheggoe.aoc26.Day01.lines

object Day01 extends AocDay(1) {
  def partOne(using Input): Int =
    val counts = lines.groupMapReduce(_.toInt)(_ => 1)(_ + _)
    val ranked = counts.toSeq.sortBy(_._2)(using Ordering.Int.reverse)
    ranked.take(3).map(_._1).product

  def partTwo(using Input): Any = ???

}
