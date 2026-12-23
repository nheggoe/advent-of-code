package dev.nheggoe.aoc26

import dev.nheggoe.aoc.{AocDay, Input, St}

import scala.util.matching.Regex

object Day05 extends AocDay[Int](5) {
  def partOne(using Input): Answer = {
    reachableNumbers
      .drop(3)
      .next()
      .sum
  }
  def partTwo(using Input): Answer = {
    reachableNumbers
      .sliding(2)
      .collectFirst { case Seq(prev, next) if prev.size == next.size => next.sum }
      .get
  }

  def reachableNumbers(using Input): Iterator[Set[Int]] = {
    val buttons = parseButtons.run(input).value
    Iterator.iterate(Set(0))(seen => seen ++ seen.flatMap(n => buttons.map(press(n, _))))
  }

  type Parser[A] = St[A, String]
  def parseButtons: Parser[List[Button]] = St { case s"${Buttons(bs)}" => (bs, "") }
  enum Button {
    case Append(digits: Int)
    case Multiply(factor: Int)
    case Divide(divisor: Int)
    case Replace(from: Int, to: Int)
    case Octal
    case Backspace
  }
  object Button {
    val NumberRe: Regex = """(\d+)""".r
    def unapply(s: String): Option[Button] = s match {
      case "[oct]"                             => Some(Octal)
      case "[bksp]"                            => Some(Backspace)
      case s"[${NumberRe(n)}]"                 => n.nn.toIntOption.map(Append(_))
      case s"[*${NumberRe(n)}]"                => n.nn.toIntOption.map(Multiply(_))
      case s"[/${NumberRe(n)}]"                => n.nn.toIntOption.map(Divide(_))
      case s"[${NumberRe(x)}->${NumberRe(y)}]" =>
        x.nn.toIntOption.zip(y.nn.toIntOption).map(Replace(_, _))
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
  def press(display: Int, button: Button): Int = {
    val updated = button match {
      case Button.Append(digits)    => s"$display$digits".toInt
      case Button.Multiply(factor)  => display * factor
      case Button.Divide(divisor)   => display / divisor
      case Button.Replace(from, to) => display.toString.replaceAll(from.toString, to.toString).toInt
      case Button.Octal             => display.toOctalString.toInt
      case Button.Backspace         => display / 10
    }
    if updated.toString.length > 4 then display else updated
  }

  def pressAll(buttons: List[Button]): Int = buttons.foldLeft(0)(press)

}
