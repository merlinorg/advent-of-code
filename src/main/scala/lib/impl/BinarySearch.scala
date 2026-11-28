package org.merlin.aoc
package lib.impl

import IteratorOps.*
import OptionOps.*

object BinarySearch:

  def linearSearch[A](i0: Int)(f: Int => Option[A]): A =
    Iterator.iterate(i0)(_ + 1).findMap(f)

  // the value produced by the lowest successful input
  def binarySearch[A](i0: Int)(f: Int => Option[A]): A =
    Iterator
      .iterate((0, i0, Option.empty[A])): (min, max, value) =>
        val next = if value.isDefined then (min + max) / 2 else max
        f(next) match
          case None if value.isDefined => (next, max, value)
          case None                    => (next, max * 2, None)
          case Some(result)            => (min, next, Some(result))
      .findMap: (min, max, result) =>
        result.when(max == min + 1)
end BinarySearch
