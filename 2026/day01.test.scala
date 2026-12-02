package `2026`.day01

import munit.FunSuite

class Tests extends FunSuite:
  val example = Vector(57, 57, 55, 57, 76, 78, 57, 45, 43, 78, 43, 76, 43, 78,
    57, 45, 57, 76, 43, 43, 76)

  test("part 1"):
    assertEquals(part1(example), 186276L)

  test("part 2"):
    assertEquals(part2(example), 193050L)
