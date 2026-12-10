package dev.nheggoe.aoc26

import dev.nheggoe.aoc.{AocDay, Input}

import scala.Conversion.into
import scala.annotation.tailrec

object Day04 extends AocDay[Int](4) {
  val colors: List[Char] = "roygbv".toList
  def partOne(using Input): Answer = {
    lines.map(_.toList.minimumInstruction).map(_.length).sum
  }

  extension (s: into[List[Char]])
    def variants: List[List[Char]] = s match {
      case Nil       => List(Nil)
      case x :: rest =>
        for {
          tails = rest.variants
          h <- if x == '?' then colors else List(x)
          t <- tails
        } yield h :: t
    }

    @tailrec private def isRepeatOf(seq: List[Char]): Boolean = {
      (s, seq) match {
        case (Nil, _)                         => true
        case ('?' :: y1, x2 :: y2)            => y1.isRepeatOf(y2 ::: x2 :: Nil)
        case (x1 :: y1, x2 :: y2) if x1 == x2 => y1.isRepeatOf(y2 ::: x2 :: Nil)
        case _                                => false
      }
    }

    private def minimumInstruction: List[Char] = {
      (1 `to` s.length).view.flatMap { n =>
        val (seq, rest) = s.splitAt(n)
        seq.variants.find(rest.isRepeatOf)
      }.head
    }

  def partTwo(using Input): Answer = ???
}
