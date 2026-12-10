package dev.nheggoe.aoc24

import dev.nheggoe.aoc.{AocDay, Input}

object Day04 extends AocDay[Int](4) {

  case class Matrix(data: Seq[Seq[Char]]) {

    def diagonalsDownRight: Matrix = {
      val rows = data.size
      val cols = data.head.size

      Matrix(for { i <- -(cols - 1) `until` rows } yield {
        for {
          r <- data.indices
          c <- data.head.indices
          if r - c == i
        } yield data(r)(c)
      })
    }

    def diagonalsDownLeft: Matrix = {
      val rows = data.size
      val cols = data.head.size

      Matrix(for { i <- 0 `until` (rows + cols - 1) } yield {
        for {
          r <- data.indices
          c <- data.head.indices
          if r + c == i
        } yield data(r)(c)
      })
    }

    def countWord(target: String): Int = {
      Seq(
        countVertical(target),
        countHorizontal(target),
        countDiagonal(target)
      ).sum
    }

    def transpose: Matrix = Matrix(data.transpose)

    def countVertical(target: String): Int = {
      this.transpose.countHorizontal(target)
    }

    def countHorizontal(target: String): Int = {
      data
        .map { _.mkString("") }
        .map { line =>
          target.r.findAllIn(line).size + target.reverse.r.findAllIn(line).size
        }
        .sum
    }

    def countDiagonal(target: String): Int = {
      val left = this.diagonalsDownLeft
      val right = this.diagonalsDownRight

      left.countHorizontal(target) + right.countHorizontal(target)
    }

    def fromA(): Seq[Matrix] = {
      var matrices: Seq[Matrix] = Nil
      for (i <- data.indices) {
        for (j <- data.head.indices) {
          if (
              data(i)(j) == 'A'
              && i - 1 >= 0
              && data.indices.contains(i + 1)
              && j - 1 >= 0
              && data.head.indices.contains(j + 1)
            )
          then
            val matrix = Matrix(
              for { a <- i - 1 `to` i + 1 } yield {
                for { b <- j - 1 `to` j + 1 } yield {
                  data(a)(b)
                }
              }
            )
            matrices = matrices ++ Seq(matrix)
        }
      }
      matrices
    }
  }

  object Matrix {
    def fromLines(lines: Seq[String]): Matrix = {
      Matrix(lines.map(_.toCharArray.toSeq))
    }
  }

  def partOne(using Input): Answer = {
    val matrix = Matrix.fromLines(input.split("\n").toSeq)
    matrix.countWord("XMAS")
  }

  def partTwo(using Input): Answer = {
    val matrix = Matrix.fromLines(input.split("\n").toSeq)
    val target = "MAS"
    val matrices = matrix.fromA()
    matrices
      .map { m =>
        val left = m.diagonalsDownLeft.countHorizontal(target)
        val right = m.diagonalsDownRight.countHorizontal(target)
        left == 1 && right == 1
      }
      .count(_ == true)
  }
}
