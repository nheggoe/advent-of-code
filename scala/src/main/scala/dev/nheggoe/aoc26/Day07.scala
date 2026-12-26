package dev.nheggoe.aoc26

import dev.nheggoe.aoc.{AocDay, Input}
import dev.nheggoe.aoc26.Day07.Coordinate
import dev.nheggoe.aoc26.Day07.Instruction.{At, Between}

object Day07 extends AocDay[Coordinate](7) {
  val startKey = "SHOVEL"
  def partOne(using Input): Answer = {
    val map = lines.map { case s"${Instruction((key, value))}" => key -> value }.toMap
    val start = map(startKey)
    (startKey, start).eval(map.removed(startKey))._1
  }
  def partTwo(using Input): Answer = ???

  case class Coordinate(x: Int, y: Int) {
    def offset(offsetX: Int, offsetY: Int): Coordinate = {
      Coordinate(x + offsetX, y + offsetY)
    }

    override def toString: String = s"$x,$y"
  }
  extension (c: Coordinate)
    infix def <|>(other: Coordinate) = Coordinate((c.x + other.x) / 2, (c.y + other.y) / 2)

  enum Instruction {
    case At(coordinate: Coordinate)
    case From(offset: Coordinate, source: String)
    case Between(source1: String, source2: String)
  }
  object Instruction {
    def unapply(s: String): Option[(key: String, ins: Instruction)] = s match {
      case s"$source is at $x,$y"            => Some((source, At(Coordinate(x.toInt, y.toInt))))
      case s"$target is between $k1 and $k2" => Some((target, Between(k1, k2)))
      case s"$target is $x,$y from $source"  =>
        Some((target, From(Coordinate(x.toInt, y.toInt), source)))
      case _ => None
    }
  }
  type LookUpTable = Map[String, Instruction]
  type LookupEntry = (key: String, ins: Instruction)
  extension (entry: LookupEntry)
    def eval(lookup: LookUpTable): (Coordinate, LookUpTable) = entry.ins match {
      case Instruction.At(coordinate)       => (coordinate, lookup)
      case Instruction.From(offset, source) => {
        val ins = lookup(source)
        val (c, l) = (source, ins).eval(lookup)
        val finalC = c.offset(offset.x, offset.y)
        (finalC, l.updated(entry.key, At(finalC)))
      }
      case Instruction.Between(source1, source2) => {
        val ins1 = lookup(source1)
        val ins2 = lookup(source2)
        val (c1, l1) = (source1, ins1).eval(lookup)
        val (c2, l2) = (source2, ins2).eval(l1)
        val finalC = c1 <|> c2
        (finalC, l2.updated(entry.key, At(finalC)))
      }
    }

}
