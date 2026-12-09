package dev.nheggoe.aoc26

import dev.nheggoe.aoc.{AocDay, Input}

import scala.util.Try

object Day03 extends AocDay[Int](3) {

  val tree: Char = '#'
  extension (char: Char) def isTree: Boolean = char == tree

  type Forest = Seq[Seq[Char]]
  extension (f: Forest)
    def dimensions: (Int, Int) = (f.length, f.head.length)
    def apply(c: Coordinate): Option[Char] = Try { Some(f(c.row)(c.column)) }.getOrElse(None)

    def isArtificial(coordinate: Coordinate, offset: Int): Boolean = {
      coordinate.square(offset).forall(f(_).exists(_ == tree))
    }

    def isArtificial(coordinate: Coordinate, offset: Offset): Boolean = {
      coordinate.diag(offset).forall(f(_).exists(_ == tree))
    }

  type Offset = (row: Int, col: Int)
  case class Coordinate(row: Int, column: Int):
    def square(offset: Int): List[Coordinate] = diag((0, offset))
    def diag(offset: Offset): List[Coordinate] = {
      this ::
        Coordinate(row + offset.row, column + offset.col) ::
        Coordinate(row + offset.col, column - offset.row) ::
        Coordinate(row + offset.row + offset.col, column + offset.col - offset.row) ::
        Nil
    }

  def partOne(using Input): Answer =
    val forests = for {
      forest: Forest = lines.map(_.toSeq)
      (maxRow, maxCol) = forest.dimensions
      row <- 0 `until` (maxRow - 1)
      col <- 0 `until` (maxCol - 1)
      c = Coordinate(row, col)
      offset <- 1 `until` math.min(maxCol - col, maxRow - row)
      if forest.isArtificial(c, offset)
    } yield (c, offset)
    forests.length

  def partTwo(using Input): Answer =
    val forests = for {
      forest: Forest = lines.map(_.toSeq)
      (maxRow, maxCol) = forest.dimensions
      row <- 0 `until` (maxRow - 1)
      col <- 0 `until` (maxCol - 1)
      c = Coordinate(row, col)
      offsetRow <- 0 `until` maxRow - row
      offsetCol <- 0 `until` maxCol - col
      offset = (offsetRow, offsetCol)
      if offsetCol != 0 && forest.isArtificial(c, offset)
    } yield (c, (offsetRow, offsetCol))
    forests.length
}
