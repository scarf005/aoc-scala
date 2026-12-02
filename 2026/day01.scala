package `2026`.day01

import prelude.*

type Freqs = Vector[(Int, Int)]

def solve(take: Freqs => Freqs)(xs: Vector[Int]): Long =
  xs.frequencies.toVector.sortBy(_._2) |> take |> (_.map(_._1).product)

val part1 = solve(_.takeRight(3))
val part2 = solve(_.take(3))

@main def main() =
  val xs = readInput().getLines().toVector.map(_.toInt)

  println(part1(xs))
  println(part2(xs))
