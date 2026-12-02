package dev.nheggoe.aoc26

import dev.nheggoe.aoc.{AocDay, Input, St}

object Day02 extends AocDay(2) {

  val pattern: Seq[Char] = Seq('r', 'o', 'y', 'g', 'b', 'v')

  extension [T](seq: Seq[T])
    def cycle: LazyList[T] = LazyList.continually(seq).flatten
    def rankedOptimalInstructions(t: T): List[T] = {
      cycle.dropWhile(_ != t).tail.take(seq.length).reverse.toList
    }

  type Cursor[A] = St[A, LazyList[Char]]

  def advanceTo(char: Char): Cursor[Int] = St { cursor =>
    val (prefix, rest) = cursor.tail.span(_ != char)
    (prefix.length + 1, rest)
  }

  val ranked: Cursor[List[Char]] = St { cursor =>
    (cursor.tail.take(pattern.length).reverse.toList, cursor)
  }

  def partOne(using Input): Int = {
    val initial: Cursor[Int] = St(s => (0, s))
    input.toSeq
      .foldLeft(initial) { (acc, instruction) =>
        for {
          total <- acc
          steps <- advanceTo(instruction)
        } yield total + steps
      }
      .run(pattern.cycle)
      .value
  }

  def partTwo(using Input): Int = {
    LazyList
      .unfold((pattern.cycle, input.toList)) {
        case (_, Nil) => None

        case (cursor, instructions) =>
          val program = for {
            candidates <- ranked
            instruction = candidates.find(instructions.contains).get
            steps <- advanceTo(instruction)
          } yield (steps, instructions.pop(instruction))

          val ((steps, remaining), rest) = program.run(cursor)

          Some((steps, (rest, remaining)))
      }
      .sum
  }

  extension [T](l: List[T])
    private def pop(t: T): List[T] = l match
      case head :: tail if head == t => tail
      case head :: tail              => head :: tail.pop(t)
      case _                         => l

}
