package `2015`.day04

import prelude.*
import java.security.MessageDigest
import scala.collection.parallel.CollectionConverters.*

def md5(s: String) =
  MessageDigest
    .getInstance("MD5")
    .digest(s.getBytes)
    .map("%02x".format(_))
    .mkString

def solve(n: Int)(input: String) =
  val zeros = "0" * n

  Iterator
    .from(0)
    .grouped(10_000)
    .flatMap(_.par.filter(x => md5(s"$input$x").startsWith(zeros)).seq.headOption)
    .next()

def part1 = solve(n = 5)
def part2 = solve(n = 6)

@main def main() =
  val input = readInput().mkString.trim

  println(part1(input))
  println(part2(input))
