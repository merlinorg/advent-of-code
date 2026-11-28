package org.merlin.aoc
package year2018.day14

import lib.{*, given}

@main def part1(): Unit =
  println(part1(sample1))
  println(part1(actual))

@main def part2(): Unit =
  println(part2(sample2))
  println(part2(actual))

val sample1: String = load("sample1.txt")
val sample2: String = load("sample2.txt")
val actual: String  = load("actual.txt")

def part1(input: String): Long =
  val n = input.toInt
  recipeIterator.findMap: (recipes, _, _) =>
    Option.when(recipes.size > n + 10):
      recipes.slice(n, n + 10).mkString.toLong
end part1

def part2(input: String): Int =
  val key = input.toVector.map(_.asDigit)
  recipeIterator.findMap: (recipes, _, _) =>
    Option(recipes.indexOfSlice(key, recipes.size - key.size - 1)).filter(_ >= 0)
end part2

def recipeIterator: Iterator[(Vector[Int], Int, Int)] =
  Iterator
    .iterate((Vector(3, 7), 0, 1)): (recipes, elf0, elf1) =>
      val newRecipes = recipes ++ (recipes(elf0) + recipes(elf1)).toString.map(_.asDigit)
      (newRecipes, (elf0 + 1 + recipes(elf0)) % newRecipes.size, (elf1 + 1 + recipes(elf1)) % newRecipes.size)
