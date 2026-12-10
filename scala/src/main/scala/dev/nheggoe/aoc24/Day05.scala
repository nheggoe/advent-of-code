package dev.nheggoe.aoc24

import dev.nheggoe.aoc.{AocDay, Input}

import scala.collection.mutable.ArrayBuffer

object Day05 extends AocDay[Int](5) {

  def parseInput(input: String): (Seq[String], Seq[String]) = {
    input.linesIterator.filterNot(_.isBlank).toSeq.partition(_.contains('|'))
  }

  def partOne(using Input): Answer = {
    pageSeq(input)
      .filter(seq => isValid(seq, indexMap(input)))
      .map(seq => seq(seq.size / 2))
      .sum
  }

  def partTwo(using Input): Answer = {
    val ruleIndex = indexMap(input)
    pageSeq(input)
      .filterNot(isValid(_, ruleIndex))
      .map(fixSeq(_, ruleIndex))
      .map(seq => seq(seq.size / 2))
      .sum
  }

  private def fixSeq(
      nums: Seq[Int],
      ruleIndex: Map[Int, Set[Int]]
  ): Seq[Int] = {
    val mutableCopy = ArrayBuffer.from(nums)
    val size = nums.size

    for (i <- size - 1 `to` 1 `by` -1) {
      var mustComeAfter = ruleIndex.getOrElse(mutableCopy(i), Set.empty[Int])
      while mutableCopy.iterator.slice(0, i).exists(mustComeAfter) do {
        val temp = mutableCopy.remove(i)
        mutableCopy.prepend(temp)
        mustComeAfter = ruleIndex.getOrElse(mutableCopy(i), Set.empty[Int])
      }
    }
    mutableCopy.toSeq
  }

  private def pageSeq(input: String): Seq[Seq[Int]] = {
    val (_, pages) = parseInput(input)
    pages.map(_.split(',').map(_.toInt).toSeq)
  }

  private def indexMap(input: String): Map[Int, Set[Int]] = {
    val (rules, _) = parseInput(input)
    rules
      .map(_.split('|').map(_.toInt))
      .groupBy(_.head)
      .view
      .mapValues(_.map(_.last).toSet)
      .toMap
  }

  private def isValid(
      nums: Seq[Int],
      ruleIndex: Map[Int, Set[Int]]
  ): Boolean = {
    nums.indices.drop(1).reverse.forall { i =>
      val mustComeAfter = ruleIndex.getOrElse(nums(i), Set.empty[Int])
      !nums.iterator.slice(0, i).exists(mustComeAfter)
    }
  }
}
