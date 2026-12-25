package dev.nheggoe.aoc26

import dev.nheggoe.aoc.{AocDay, Input}

object Day06 extends AocDay[Int](6) {
  def partOne(using Input): Answer =
    Iterator
      .iterate(nodes) { ns =>
        val (outer, inner) = ns.partition((_, v) => v.size != 4)
        inner.map((k, v) => (k, v -- outer.keys.toSet))
      }
      .dropWhile(_.size != 1)
      .next()
      .keys
      .head

  def partTwo(using Input): Answer = ???

  def nodes(using Input): Map[Int, Set[Int]] = {
    lines
      .flatMap { case s"${Nodes(neighbors)}" => neighbors }
      .groupBy(_._1)
      .view
      .mapValues(_.map(_._2))
      .mapValues(_.reduce(_ ++ _))
      .toMap
  }

  object Nodes {
    def unapply(s: String): Option[Map[Int, Set[Int]]] = {
      s match {
        case s"$from-$to" => {
          val x = from.toInt
          val ns = to.split(",").map(n => n.toInt).toList
          Some(ns.foldLeft(Map.empty[Int, Set[Int]]) { (neighbors, n) =>
            neighbors
              .updatedWith(x)(s => Some(s.getOrElse(Set.empty) + n))
              .updatedWith(n)(s => Some(s.getOrElse(Set.empty) + x))
          })
        }
        case _ => None
      }
    }
  }

//  extension (sc: StringContext)
//    def edge(args: Any*): Edges = sc.s(args*) match {
//      case s"${Edges(edges)}" => edges
//      case other              => sys.error(s"not a edge definition: $other")
//    }
//
//  def x(using Input) = {}
}
