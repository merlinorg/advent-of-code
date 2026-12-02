package org.merlin.aoc
package lib

object map:
  extension [A, B](self: Map[A, B])
    def plus(a: A, b: B)(using N: Numeric[B]): Map[A, B] = self.updatedWith(a):
      case None     => Some(b)
      case Some(b2) => Some(N.plus(b2, b))

    def minus(a: A)(using N: Numeric[B]): Map[A, B] = self.updatedWith(a):
      case None    => None
      case Some(b) => Some(N.minus(b, N.one)).filterNot(_ == N.zero)

    def union[C](a: A, c: C)(using S: B =:= Set[C]): Map[A, B] = self.updatedWith(a):
      case None    => Some(S.flip(Set(c)))
      case Some(b) => Some(S.flip(S(b) + c))

    def union[C](ac: (A, C))(using S: B =:= Set[C]): Map[A, B] =
      self.union(ac(0), ac(1))

    def unionAll[C](ac: Map[A, C])(using S: B =:= Set[C]): Map[A, B] =
      ac.foldLeft(self)(_.union(_))

    def append[C](a: A, c: C)(using V: B =:= Vector[C]): Map[A, B] = self.updatedWith(a):
      case None    => Some(V.flip(Vector(c)))
      case Some(b) => Some(V.flip(V(b) :+ c))
  end extension
end map
