package org.merlin.aoc
package lib

import scala.collection.mutable

object queue:

  extension [A](self: mutable.Queue[A])
    def obliterator: Iterator[A] = new Iterator[A]:
      override def hasNext: Boolean = self.nonEmpty
      override def next(): A        = self.dequeue()

  extension [A](self: mutable.PriorityQueue[A])
    def obliterator: Iterator[A] = new Iterator[A]:
      override def hasNext: Boolean = self.nonEmpty
      override def next(): A        = self.dequeue()

  object Queue:
    def find[A, B](a: A*)(f: A => Either[Iterable[A], B]): Option[B] =
      val queue  = mutable.Queue(a*)
      var result = Option.empty[B]
      while queue.nonEmpty && result.isEmpty do
        f(queue.dequeue()) match
          case Right(b) => result = Some(b)
          case Left(a)  => queue.enqueueAll(a)
      result

    def search[A, B](a: A*)(f: A => Either[Iterable[A], B]): B = find(a*)(f).get

    def explore[A](a: A)(f: A => Iterable[A]): Unit =
      val queue = mutable.Queue(a)
      queue.obliterator.foreach: a =>
        queue.enqueueAll(f(a))
  end Queue

  // see also:
  //  def bfsMap[A, B](a: A)(f: A => Either[Iterable[A], B]): Vector[B] =
  //    bfsImpl[A, B, mutable.ArrayBuffer[B]](a, mutable.ArrayBuffer.empty[B], _ += _)(f).toVector

  trait Priority[A]:
    type Order
    type Dedup
    def ordering: Ordering[Order]
    def priority(a: A): Order
    def dedup(a: A): Option[Dedup]

  private def noDedup[A](a: A): None.type = None

  object Priority:
    /** A [[Priority]] whose `Order` and `Dedup` types are statically known. */
    type Aux[A, B, C] = Priority[A] { type Order = B; type Dedup = C }

    /** Prefer higher numbers. */
    def most[A, B: Ordering, C](priority: A => B, dedup: A => C): Aux[A, B, C] =
      new Impl(priority, a => Some(dedup(a)))
    def most[A, B: Ordering](priority: A => B): Aux[A, B, Nothing]             =
      new Impl(priority, noDedup)

    /** Prefer lower numbers. */
    def least[A, B: Ordering, C](priority: A => B, dedup: A => C): Aux[A, B, C] =
      new Impl(priority, a => Some(dedup(a)))(using Ordering[B].reverse)
    def least[A, B: Ordering](f: A => B): Aux[A, B, Nothing]                    =
      new Impl(f, noDedup)(using Ordering[B].reverse)

    private class Impl[A, B, C](f: A => B, g: A => Option[C])(using ord: Ordering[B]) extends Priority[A]:
      override type Order = B
      override type Dedup = C
      override def ordering: Ordering[B]  = ord
      override def priority(a: A): B      = f(a)
      override def dedup(a: A): Option[C] = g(a)
  end Priority

  object PriorityQueue:
    def search[A, B](a: A*)(using P: Priority[A])(f: A => Either[Iterable[A], B]): B =
      impl(a, f)._1.get

    // Explore the space, returning all visited locations and their priority
    def explore[A](a: A*)(using P: Priority[A])(f: A => Iterable[A]): Map[P.Dedup, P.Order] =
      impl(a, a => Left(f(a)))._2

    private def impl[A, B](a: Seq[A], f: A => Either[Iterable[A], B])(using
      P: Priority[A]
    ): (Option[B], Map[P.Dedup, P.Order]) =
      val init                                           = a.map(a => (a, P.priority(a)))
      val queue                                          = mutable.PriorityQueue(init*)(using P.ordering.on(_._2))
      val visited                                        = mutable.Map.empty[P.Dedup, P.Order]
      def accept(d: P.Dedup, priority: P.Order): Boolean =
        if visited.get(d).exists(p => P.ordering.gteq(p, priority)) then false
        else
          visited.update(d, priority)
          true
      var result                                         = Option.empty[B]
      while queue.nonEmpty && result.isEmpty do
        val (a, priority) = queue.dequeue()
        if P.dedup(a).forall(accept(_, priority)) then
          f(a) match
            case Right(b) => result = Some(b)
            case Left(a)  => queue.enqueue(a.toSeq.map(a => (a, P.priority(a)))*)
      end while
      (result, visited.toMap)
    end impl

  end PriorityQueue
end queue
