package dev.nheggoe.aoc26

import dev.nheggoe.aoc.{AocDay, Input, St}

import scala.util.matching.Regex

object Day05 extends AocDay[Int](5) {
  def partOne(using Input): Answer = {
    val buttons = parseButtons.run(input).value
    Iterator
      .iterate(Set(0))(seen => seen ++ seen.flatMap(n => buttons.map(press(n, _))))
      .drop(3)
      .next()
      .sum
  }
  def partTwo(using Input): Answer = {
    val buttons = parseButtons.run(input).value
    var maxElem = 0
    Iterator
      .iterate(Set(0))(seen => seen ++ seen.flatMap(n => buttons.map(press(n, _))))
      .dropWhile(set => {
        if set.size == maxElem then false else { maxElem = set.size; true }
      })
      .next()
      .sum
  }

  type Parser[A] = St[A, String]
  def parseButtons: Parser[List[Button]] = St { case s"${Buttons(bs)}" => (bs, "") }
  into enum Button {
    case Number(n: Int)
    case Multiply(factor: Int)
    case Divide(divisor: Int)
    case Mapping(from: Int, to: Int)
    case Octal
    case Backspace
  }
  object Button {
    given Conversion[Int, Button] = n => Number(n)
    given Conversion[String, Button] = s =>
      unapply(s) match {
        case Some(value) => value
        case None        => unreachable
      }

    val NumberRe: Regex = """(\d+)""".r
    def unapply(s: String): Option[Button] = s match {
      case "[oct]"                             => Some(Octal)
      case "[bksp]"                            => Some(Backspace)
      case s"[${NumberRe(n)}]"                 => n.nn.toIntOption.map(Number(_))
      case s"[*${NumberRe(n)}]"                => n.nn.toIntOption.map(Multiply(_))
      case s"[/${NumberRe(n)}]"                => n.nn.toIntOption.map(Divide(_))
      case s"[${NumberRe(x)}->${NumberRe(y)}]" =>
        x.nn.toIntOption.zip(y.nn.toIntOption).map(Mapping(_, _))
      case _ => None
    }
  }
  object Buttons {
    def unapply(s: String): Option[List[Button]] = {
      val parsed = s.trim.split("""(?<=])\s*""").toList.map(Button.unapply)
      Option.when(parsed.forall(_.isDefined))(parsed.flatten)
    }
  }

  extension (sc: StringContext) {
    def btn(args: Any*): List[Button] = sc.s(args*) match {
      case ""          => Nil
      case Buttons(bs) => bs
      case other       => sys.error(s"not a button sequence: $other")
    }
  }
  def press(n: Int, button: Button): Int = {
    val res = button match {
      case Button.Number(a)         => s"$n$a".toInt
      case Button.Multiply(factor)  => n * factor
      case Button.Divide(divisor)   => n / divisor
      case Button.Mapping(from, to) => n.toString.replaceAll(from.toString, to.toString).toInt
      case Button.Octal             => n.toOctalString.toInt
      case Button.Backspace         => n / 10
    }
    if res.toString.length > 4 then n else res
  }

  def eval(buttons: List[Button]): Int = buttons.foldLeft(0)(press)

}
