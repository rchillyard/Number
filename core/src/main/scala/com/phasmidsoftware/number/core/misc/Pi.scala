package com.phasmidsoftware.number.core.misc

import com.phasmidsoftware.number.core.misc.Benchmark.Repetitions
import com.phasmidsoftware.number.core.misc.Variance.rootSumSquares

import scala.concurrent.*
import scala.concurrent.ExecutionContext.Implicits.global
import scala.util.Random

object Pi {

  // NOTE getCoordinate was a `lazy val`, so it was evaluated once and memoized. `continually`
  // takes its element by name, but a memoized lazy val yields the same Double every time, and
  // both streams read the SAME val, so every one of the n points was the identical point (x, x).
  // The filter then kept all n of them or none, and calculatePi returned 4.0 or 0.0, never pi.
  // That is why the benchmark test in BenchmarkSpec was commented out as one that "may fail"
  // (#606): it failed every time. A `def` is evaluated per element, which is what a Monte Carlo
  // estimate needs.
  def getPoints(n: Int)(implicit r: Random): LazyList[(Double, Double)] = {
    def getCoordinate: Double = (r.nextDouble() - 0.5) * 2

    def radius(t: (Double, Double)): Double =
      rootSumSquares(t._1, t._2)

    val xs = LazyList.continually(getCoordinate)
    val ys = LazyList.continually(getCoordinate)
    val zs = xs zip ys
    zs take n filter (radius(_) < 1)
  }

  def calculatePi(n: Int)(implicit r: Random): Double =
    4.0 * getPoints(n).length / n

}

object PiMain {
  def doMain(): Unit = {
    import scala.concurrent.duration.DurationInt
    import scala.language.postfixOps

    implicit val r: Random = Random
    val N = 10_000_000
    val p = 2

    val (result, milliseconds) = 1.times {
      val xfs: Seq[Future[Double]] = Seq.fill(p)(Future(Pi.calculatePi(N)))
      val xs: Seq[Double] = Await.result(Future.sequence(xfs), 100 second)
      xs.sum / xs.length
  }

    println(s"result: $result, milliseconds: $milliseconds")

  }

  def main(args: Array[String]): Unit = doMain()
}
