package org.merlin.aoc
package lib

object gauss:

  def solve(variable: String, constraints: Vector[(Row, Double)]): Option[Double] =
    val matrix = constraints.foldLeft(Map.empty[String, Row]):
      case (matrix, (row, constant)) =>
        matrix.add(row + (Constant -> constant))
    val row    = matrix(variable)
    Option.when((row - variable - Constant).values.forall(_.abs < Epsilon))(row(Constant))
  end solve

  extension (self: Matrix)
    def add(constraint: Row): Matrix =
      val row = self.foldLeft(constraint)(_.eliminate.tupled(_))
      row
        .find((variable, value) => variable != Constant && value.abs >= Epsilon)
        .fold(self): (pivot, value) =>
          val normalized = row.view.mapValues(_ / value).toMap
          self.view.mapValues(_.eliminate(pivot, normalized)).toMap + (pivot -> normalized)

  extension (self: Row)
    def eliminate(variable: String, coefficients: Row): Row =
      val value = self.getOrElse(variable, 0.0)
      if value.abs < Epsilon then self
      else
        coefficients.foldLeft(self):
          case (equation, (a, v)) =>
            equation.updated(a, equation.getOrElse(a, 0.0) - value * v)

  type Row    = Map[String, Double]
  type Matrix = Map[String, Row]
  private val Epsilon  = 1.0e-10
  private val Constant = "#"

end gauss
