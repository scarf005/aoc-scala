package prelude

import scala.io.Source.fromFile
import scala.io.BufferedSource

export scala.io.Source.fromFile

/** Reads input file for Advent of Code solutions. Maps the caller's package
  * name to input file location:
  *   - Package "2024.day01" reads from ".cache/2024/1.txt"
  *   - Package "2015.day25" reads from ".cache/2015/25.txt"
  *
  * Example:
  * {{{
  * package `2024`.day01
  *
  * val input = readInput().getLines().toVector
  * }}}
  */
def readInput(): BufferedSource =
  Thread.currentThread.getStackTrace()(2).getClassName match
    case s"$year.day$day.$_" => fromFile(s".cache/$year/${day.toInt}.txt")
    case name => throw IllegalArgumentException(s"Invalid name format $name")
