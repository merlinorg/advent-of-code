package org.merlin.aoc
package lib

import scala.collection.immutable.TreeMap

object interval:
  type Interval = (Long, Long)

  opaque type Diet = TreeMap[Long, Long]

  object Diet:
    val empty: Diet                       = TreeMap.empty
    def apply(intervals: Interval*): Diet = intervals.toDiet

  extension (self: Diet)
    def contains(a: Long): Boolean = self.maxBefore(a + 1).exists(_.max >= a)

    def size: Long = self.iterator.sumMap(i => i.max - i.min + 1)

    def +(interval: Interval): Diet = add(interval)

    private def add(interval: Interval): Diet =
      if interval.isEmpty then self
      else
        val start   = self.maxBefore(interval.min).filter(_.max >= interval.min - 1).fold(interval.min)(_.min)
        val overlap = self.rangeFrom(start).rangeTo(interval.max + 1)
        (self -- overlap.keys).updated(start, overlap.lastOption.fold(interval.max)(_.max max interval.max))

    def -(interval: Interval): Diet =
      val start   = self.maxBefore(interval.min).filter(_.max >= interval.min).fold(interval.min)(_.min)
      val overlap = self.rangeFrom(start).rangeTo(interval.max)
      if overlap.isEmpty || interval.isEmpty then self
      else
        val (first, last) = (overlap.head, overlap.last)
        (self -- overlap.keys)
          ++ Option.when(first.min < interval.min)(first.min -> (interval.min - 1))
          ++ Option.when(last.max > interval.max)((interval.max + 1) -> last.max)

    def flatMap(f: Interval => IterableOnce[Interval]): Diet =
      self.iterator.flatMap(f).foldLeft(Diet.empty)(_.add(_))
  end extension

  extension (self: Iterable[Interval]) def toDiet: Diet = self.foldLeft(Diet.empty)(_.add(_))

  extension (self: Interval)
    def min = self._1
    def max = self._2

    infix def intersects(other: Interval): Boolean =
      min <= other.max && max >= other.min

    def contains(a: Long): Boolean = a >= min && a <= max

    def range: Long = (max - min + 1) max 0

    def isEmpty: Boolean = min > max
  end extension

  object Interval:
    def unapply(string: String): Option[(Long, Long)] = PartialFunction.condOpt(string):
      case s"${L(a)}-${L(b)}" => a -> b
end interval
