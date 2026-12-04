package org.merlin.aoc
package year2017.day20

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

def part1(input: String): Int =
  val particles = input.parse
  val minA      = particles.map(_.a.magnitude).min
  val mins      = particles.filter(_.a.magnitude == minA)
  Iterator
    .iterate(mins): particles =>
      particles.map(_.move)
    .findMap: particles =>
      Option.when(particles.forall(_.escaping)):
        particles.minBy(_.p.magnitude).i
end part1

def part2(input: String): Int =
  Iterator
    .last(input.parse): particles =>
      val collisions = particles.allPairs
        .flatMap: (p0, p1) =>
          val (dp, dv, da) = ((p1.p - p0.p), (p1.v - p0.v), (p1.a - p0.a))
          val xts          = quadraticSolution(da.x, dv.x * 2 + da.x, dp.x * 2)
          val yts          = quadraticSolution(da.y, dv.y * 2 + da.y, dp.y * 2)
          val zts          = quadraticSolution(da.z, dv.z * 2 + da.z, dp.z * 2)
          (xts & yts & zts).filter(_ >= 0).strengthR(Set(p0.i, p1.i))
      collisions
        .minByOption(_._1)
        .map: (t, _) =>
          val destroyed = collisions.filter(_._1 == t).flatMap(_._2).toSet
          particles.filterNot(p => destroyed(p.i))
    .size
end part2

type Particle = (p: Vec3, v: Vec3, a: Vec3, i: Int)

extension (self: Particle)
  def move: Particle       =
    (self.p + self.v + self.a, self.v + self.a, self.a, self.i)
  def escaping: Boolean    =
    (self.p + self.v).magnitude > self.p.magnitude
  def at(t: Int): Particle =
    (self.p + self.v * t + self.a * ((t + 1) * t / 2), self.v + self.a * t, self.a, self.i)

extension (self: String)
  def parse: Vector[Particle] = self.linesv.zipWithIndex.collect:
    case (s"p=<${Vec3(p)}>, v=<${Vec3(v)}>, a=<${Vec3(a)}>", i) => (p, v, a, i)
