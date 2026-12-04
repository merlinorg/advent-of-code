package org.merlin.aoc
package lib

object number:
  class Extrema[A](val min: A, val max: A)

  given Extrema[Long] = new Extrema(Long.MinValue, Long.MaxValue)
  given Extrema[Int]  = new Extrema(Int.MinValue, Int.MaxValue)

  /** All integral solutions to a.x^2 + b.x + c = 0 */
  def quadraticSolution(a: Int, b: Int, c: Int): Set[Int] =
    val bac     = b.toLong * b - 4L * c * a
    val results = if a == 0 && b != 0 then Set(-c.toLong / b)
    else if bac < 0 || a == 0 then Set.empty
    else
      val sq = Math.sqrt(bac.toDouble).toLong
      Set((-b - sq) / 2 / a, (-b + sq) / 2 / a)
    results.filter(t => a * t * t + b * t + c == 0).map(_.toInt)
  end quadraticSolution
end number
