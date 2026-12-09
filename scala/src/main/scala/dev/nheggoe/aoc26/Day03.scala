package dev.nheggoe.aoc26

import dev.nheggoe.aoc.{AocDay, Input}

object Day03 extends AocDay[Int](3) {

  val tree: Char = '#'
  extension (char: Char) def isTree: Boolean = char == tree

  type Forest = Seq[Seq[Char]]
  extension (f: Forest)
    def dimensions: (Int, Int) = (f.length, f.head.length)
    def apply(c: Coordinate): Char = f(c.row)(c.column)

    def isSquare(coordinate: Coordinate, offset: Int): Boolean = {
      coordinate.square(offset).forall(f(_) == tree)
    }

  case class Coordinate(row: Int, column: Int):
    def square(offset: Int): List[Coordinate] = {
      this
        :: Coordinate(row, column + offset)
        :: Coordinate(row + offset, column)
        :: Coordinate(row + offset, column + offset)
        :: Nil
    }

//  extension (input: Input) def toForest: Forest = input.value.map(_.toList)

  def partOne(using Input): Answer =
    val forests = for {
      forest: Forest = lines.map(_.toSeq)
      (maxRow, maxCol) = forest.dimensions
      row <- 0 until (maxRow - 1)
      col <- 0 until (maxCol - 1)
      c = Coordinate(row, col)
      offset <- 1 until math.min(maxCol - col, maxRow - row)
      if forest.isSquare(c, offset)
    } yield (c, offset)
    forests.length

  def partTwo(using Input): Answer = ???
}
